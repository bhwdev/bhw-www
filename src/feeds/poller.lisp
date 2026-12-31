;;;; SPDX-FileCopyrightText: 2026  Ben H. W.<foss@bhw.name>
;;;; SPDX-License-Identifier: AGPL-3.0-or-later

(uiop:define-package #:bhw/feeds/poller
  (:use #:common-lisp)
  (:import-from #:bordeaux-threads)
  (:import-from #:cl-ppcre)
  (:import-from #:ironclad)
  (:import-from #:bhw/http #:*deadline* #:fetch)
  (:import-from #:bhw/site/layout #:escape-html)
  (:local-nicknames (#:bt #:bordeaux-threads)
                    (#:subs #:bhw/feeds/subscriptions)
                    (#:feed #:bhw/feeds/feed)
                    (#:mail #:bhw/feeds/mail)
                    (#:db #:bhw/feeds/database))
  (:export #:list-file
           #:maildir
           #:poll-feed
           #:poll-feeds
           #:start-poller
           #:stop-poller)
  (:documentation
   "RSS and Atom feeds as mail, after feed2imap-go: a thread polls the feeds
that <data-root>/feeds/feeds.scm lists (BHW/FEEDS/SUBSCRIPTIONS) and delivers
each new item as a message to the Maildir <data-root>/feeds/maildir/, one
folder for all feeds, with a feed's tags as Keywords.  mbsync fetches it from
there over SSH, by way of Dovecot.  Without the list, nothing is polled, which
the log and a message say, once.

The list is read again at each sweep, once a minute, so a feed added to it is
polled within the minute, and then each *INTERVAL*, one feed at a time.  Of a
feed polled for the first time, the items older than *UNREAD-DAYS* arrive read.
An item whose text changes replaces its message, which keeps its flags; one
whose message was deleted stays deleted.  A feed that has failed
*FAILURES-BEFORE-NOTICE* times in a row is reported by a message, once."))

(in-package #:bhw/feeds/poller)

(defparameter *interval* 3600
  "The seconds between two polls of a feed.")

(defparameter *pause* 5
  "The seconds between two feeds in a sweep, several of which can be one
server's: YouTube has a dozen of them.")

(defparameter *unread-days* 30
  "The items of a feed polled for the first time that are older than this many
days are delivered as read.")

(defparameter *failures-before-notice* 24
  "The polls that fail in a row before a message says so: a day's.")

(defparameter *user-agent* "feed-fetcher/1.0"
  "What the poller calls itself.  Not a browser: some sites set those a
puzzle that only a browser can solve.")

(defun list-file ()
  "The list of feeds, <data-root>/feeds/feeds.scm."
  (uiop:subpathname (db:feeds-directory) "feeds.scm"))

(defun maildir ()
  "The Maildir the items are delivered to."
  (uiop:subpathname (db:feeds-directory) "maildir/"))

(defvar *store-lock* (bt:make-lock "feeds-store")
  "Held while a feed's items are delivered and recorded, so that two polls
deliver none twice, and the poller is not stopped halfway.")

(defun log-line (control &rest arguments)
  (format *error-output* "feeds: ~?~%" control arguments))

;;; What an item is known by

(defun hash (&rest strings)
  "The first 128 bits of the SHA-256 of STRINGS, in hex.  No two lists of
strings are hashed as the same text."
  (ironclad:byte-array-to-hex-string
   (ironclad:digest-sequence
    :sha256
    (mail:utf-8 (format nil "~{~D:~A,~}" (loop for string in strings
                                               collect (length string)
                                               collect string))))
   :end 16))

(defun item-key (item url)
  "What ITEM of the feed at URL is known by: the feed, whatever its scheme, so
that a feed moved to https keeps its items, and the item's id, else its link,
else its text."
  (let ((feed (cl-ppcre:regex-replace "^https?:" url "")))
    (cond ((feed:item-id item) (hash feed "id" (feed:item-id item)))
          ((feed:item-link item) (hash feed "link" (feed:item-link item)))
          (t (hash feed "text" (or (feed:item-title item) "") (or (feed:item-content item) ""))))))

(defun item-digest (item)
  "The digest of what a reader sees of ITEM: its title and its content's words.
Not its markup, where feeds put what is new each time they are fetched, such
as a token in an image's URL."
  (hash (or (feed:item-title item) "")
        (feed:html-text (or (feed:item-content item) ""))))

;;; Delivery

(defun deliver-item (item key digest &key from feed-url tags now first-poll)
  "Deliver ITEM, known by KEY, unless it has been with the same DIGEST.
Return :NEW, :UPDATED or NIL."
  (let* ((known (db:entry-digest key))
         (date (feed:item-date item))
         (message (and (not (equal known digest))
                       (mail:item-message item :key key :from from :feed-url feed-url :tags tags
                                               ;; No date, or one to come, is now.
                                               :date (if date (min date now) now)))))
    (cond ((null message) nil)
          (known
           (prog1 (and (mail:replace-message (maildir) key message) :updated)
             (db:save-entry key digest)))
          (t
           (let ((file (mail:deliver (maildir) key message
                                     :flags (if (and first-poll date
                                                     (< date (- now (* *unread-days* 86400))))
                                                "S"
                                                "")))
                 (recorded nil))
             ;; Not recorded, it would be delivered again at every poll.
             (unwind-protect (progn (db:save-entry key digest)
                                    (setf recorded t))
               (unless recorded
                 (mail:delete-message file)))
             :new)))))

(defun deliver-items (feed subscription &key now first-poll)
  "Deliver the items of FEED, SUBSCRIPTION's, the last, so the oldest, first.
Return how many were new and how many updated.  An item that cannot be
delivered does not keep the others, but is an error once they are, so that the
poll counts as failed and the next one tries it again."
  (let* ((url (subs:subscription-url subscription))
         (from (or (subs:subscription-title subscription) (feed:feed-title feed) url))
         (seen (make-hash-table :test #'equal))
         (new 0)
         (updated 0)
         (failure nil))
    ;; Two items under one id would replace each other at every poll: the
    ;; first is the item.
    (dolist (item (loop for item in (feed:feed-items feed)
                        for key = (item-key item url)
                        unless (gethash key seen)
                          do (setf (gethash key seen) t)
                          and collect (cons key item) into items
                        finally (return (nreverse items))))
      (destructuring-bind (key . item) item
        (handler-case
            (case (deliver-item item key (item-digest item)
                                :from from :feed-url url :now now :first-poll first-poll
                                :tags (subs:subscription-tags subscription))
              (:new (incf new))
              (:updated (incf updated)))
          (error (condition)
            (setf failure (format nil "Cannot deliver its item ~S: ~A"
                                  (or (feed:item-title item) key) condition))))))
    (when failure
      (error "~A" failure))
    (values new updated)))

(defun deliver-notice (subscription condition now)
  "Deliver a message saying that SUBSCRIPTION's feed keeps failing, CONDITION
being the last failure."
  (let* ((url (subs:subscription-url subscription))
         (name (or (subs:subscription-title subscription) url)))
    (mail:deliver
     (maildir) (hash "notice" url (princ-to-string now))
     (mail:html-message
      :key (hash "notice" url (princ-to-string now))
      :from "Feeds" :date now :feed-url url
      :tags (subs:subscription-tags subscription)
      :subject (format nil "Feed failing: ~A" name)
      :html (format nil "<!DOCTYPE html>
<html><head><meta charset=\"utf-8\"></head><body>
<p><a href=\"~A\">~:*~A</a> has failed ~D times in a row. The last time:</p>
<pre>~A</pre>
<p>It is still polled. This is said once, until it has answered again.</p>
</body></html>
"
                    (escape-html url) *failures-before-notice*
                    (escape-html (princ-to-string condition)))))))

;;; Polling

(defun charset (headers)
  "The charset that the Content-Type in HEADERS names, or NIL."
  (cl-ppcre:register-groups-bind (charset)
      ("(?i);\\s*charset\\s*=\\s*\"?([^\\s\";]+)" (or (cdr (assoc :content-type headers)) ""))
    charset))

(defun fetch-feed (url source)
  "The FEED at URL and the reply's headers, or NIL when it has not changed
since SOURCE, its record, or NIL, was made."
  (multiple-value-bind (octets status headers)
      ;; A podcast's feed is several megabytes.
      (let ((*deadline* 120))
        (fetch url
               :user-agent *user-agent*
               :headers (and source
                             (append (and (db:etag-of source)
                                          `(("If-None-Match" . ,(db:etag-of source))))
                                     (and (db:last-modified-of source)
                                          `(("If-Modified-Since"
                                             . ,(db:last-modified-of source))))))))
    (unless (= status 304)
      (values (feed:parse-feed octets :charset (charset headers) :url url)
              headers))))

(defun poll-feed (subscription &optional (now (get-universal-time)))
  "Fetch SUBSCRIPTION's feed, deliver what is new in it and record how it went.
Return how many items were new and how many updated, or NIL when it failed,
which is logged the first time in a row."
  (let* ((url (subs:subscription-url subscription))
         (source (db:find-source url)))
    (handler-case
        (multiple-value-bind (feed headers) (fetch-feed url source)
          (bt:with-lock-held (*store-lock*)
            (multiple-value-bind (new updated)
                (if feed
                    (deliver-items feed subscription
                                   :now now
                                   :first-poll (not (and source (db:succeeded-of source))))
                    (values 0 0))
              (db:save-source url
                              :etag (if feed (cdr (assoc :etag headers)) (db:etag-of source))
                              :last-modified (if feed
                                                 (cdr (assoc :last-modified headers))
                                                 (db:last-modified-of source))
                              :checked now :succeeded now :failures 0)
              (when (plusp (+ new updated))
                (log-line "~D new, ~D updated from ~A" new updated url))
              (values new updated))))
      ;; Not only an ERROR: a document can exhaust the stack or the heap.
      (serious-condition (condition)
        (let ((failures (1+ (if source (or (db:failures-of source) 0) 0))))
          (when (= failures 1)
            (log-line "~A failed: ~A" url condition))
          (bt:with-lock-held (*store-lock*)
            (when (= failures *failures-before-notice*)
              (deliver-notice subscription condition now))
            (db:save-source url
                            :etag (and source (db:etag-of source))
                            :last-modified (and source (db:last-modified-of source))
                            :checked now
                            :succeeded (and source (db:succeeded-of source))
                            :failures failures)))
        nil))))

(defun due-p (subscription now)
  "True when SUBSCRIPTION's feed was last polled *INTERVAL* ago or more, or
never."
  (let ((source (db:find-source (subs:subscription-url subscription))))
    (or (null source)
        (>= (- now (db:checked-of source)) *interval*))))

(defvar *subscriptions* '()
  "The SUBSCRIPTIONs of the list as it last read.")

(defvar *list-problem* nil
  "Why the list last did not read, or NIL.")

(defun subscriptions ()
  "The SUBSCRIPTIONs of the list.  When it does not read, those it had when
it last did: a list sent with a paren missing does not stop the polls.  The
problem is logged once."
  (handler-case
      (prog1 (setf *subscriptions*
                   (subs:parse-subscriptions
                    (uiop:read-file-string (list-file) :external-format :utf-8)))
        (setf *list-problem* nil))
    (error (condition)
      (let ((problem (princ-to-string condition)))
        (unless (equal problem *list-problem*)
          (setf *list-problem* problem)
          (log-line "the list does not read, the one before is polled: ~A" problem)))
      *subscriptions*)))

(defun report-missing-list (now)
  "Say that there is no list: in the log, once, and by a message, once until
feeds are polled again, also when the server is started again meanwhile.  The
message is given as the last polled feed's, as the laptop shows only messages
of a feed on the list; when none was ever polled, there is no message."
  (let ((problem (format nil "there is no ~A" (uiop:native-namestring (list-file))))
        (source (db:last-source)))
    (unless (equal problem *list-problem*)
      (setf *list-problem* problem)
      (log-line "nothing is polled: ~A" problem))
    (when source
      (let ((key (hash "notice" "no list" (princ-to-string (db:checked-of source)))))
        (bt:with-lock-held (*store-lock*)
          (unless (db:entry-digest key)
            (mail:deliver
             (maildir) key
             (mail:html-message
              :key key :from "Feeds" :date now :feed-url (db:url-of source)
              :subject "Feeds not polled: no list"
              :html (format nil "<!DOCTYPE html>
<html><head><meta charset=\"utf-8\"></head><body>
<p>No feed is polled: ~A. The last poll was on ~A.</p>
<p>What leaves a feed before the list is back is missed. This is said once,
until feeds are polled again.</p>
</body></html>
"
                            (escape-html problem)
                            (mail:date-header (db:checked-of source)))))
            (db:save-entry key "notice")))))))

(defun poll-feeds (&key all)
  "Poll the feeds of the list that are due, or, with ALL, every one.  Without
a list, say so."
  (if (probe-file (list-file))
      (dolist (subscription (subscriptions))
        (when (or all (due-p subscription (get-universal-time)))
          (poll-feed subscription)
          (sleep *pause*)))
      (report-missing-list (get-universal-time))))

;;; The thread

(defvar *poller* nil
  "The thread that polls, or NIL.")

(defun poller-loop ()
  (loop
    (handler-case (poll-feeds)
      (serious-condition (condition)
        (log-line "the sweep failed: ~A" condition)))
    (sleep 60)))

(defun start-poller ()
  "Start the thread that polls the feeds, unless it runs already."
  (unless (and *poller* (bt:thread-alive-p *poller*))
    (setf *poller* (bt:make-thread #'poller-loop :name "feeds-poller"))))

(defun stop-poller ()
  "Stop the thread that polls the feeds, if it runs, but not while it delivers.
To be called before the store is closed."
  (when (and *poller* (bt:thread-alive-p *poller*))
    (bt:with-lock-held (*store-lock*)
      (bt:destroy-thread *poller*))
    (ignore-errors (bt:join-thread *poller*)))
  (setf *poller* nil))
