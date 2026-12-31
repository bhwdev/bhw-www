;;;; SPDX-FileCopyrightText: 2026  Ben H. W.<foss@bhw.name>
;;;; SPDX-License-Identifier: AGPL-3.0-or-later

(uiop:define-package #:bhw/feeds/mail
  (:use #:common-lisp)
  (:import-from #:cl-base64)
  (:import-from #:cl-ppcre)
  (:import-from #:sb-posix)
  (:import-from #:bhw/site/layout #:escape-html)
  (:local-nicknames (#:feed #:bhw/feeds/feed))
  (:export #:item-message
           #:html-message
           #:date-header
           #:utf-8
           #:deliver
           #:find-message
           #:replace-message
           #:delete-message)
  (:documentation
   "A feed's items as mail: an item as a message (RFC 5322, its HTML in one
MIME part), and the Maildir it is delivered to, which Dovecot serves over
IMAP."))

(in-package #:bhw/feeds/mail)

;;; Headers

(defun whole (text)
  "TEXT with its surrogate code points, which UTF-8 cannot hold, as U+FFFD."
  (substitute-if (code-char #xFFFD)
                 (lambda (char) (<= #xD800 (char-code char) #xDFFF))
                 text))

(defun utf-8 (text)
  "The octets of TEXT, made WHOLE, in UTF-8.  Not by flexi-streams, which takes
some characters beyond the first 65536 for surrogates, and refuses them."
  (sb-ext:string-to-octets (whole text) :external-format :utf-8))

(defun ascii-p (text)
  (every (lambda (char) (<= 32 (char-code char) 126)) text))

(defun encoded-words (text)
  "TEXT, one line, as RFC 2047 encoded words in UTF-8, one on each line of a
folded header.  A word is at most 75 characters, so 45 octets, and holds whole
characters."
  (let ((words '()) (start 0) (octets 0))
    (flet ((word (end)
             (push (format nil "=?utf-8?B?~A?="
                           (cl-base64:usb8-array-to-base64-string
                            (utf-8 (subseq text start end))))
                   words)))
      (loop for i from 0 below (length text)
            for code = (char-code (char text i))
            for width = (cond ((< code #x80) 1) ((< code #x800) 2) ((< code #x10000) 3) (t 4))
            do (when (> (+ octets width) 45)
                 (word i)
                 (setf start i octets 0))
               (incf octets width))
      (word (length text)))
    ;; A space begins each further line.
    (format nil "~{~A~^~% ~}" (nreverse words))))

(defun header-text (text)
  "TEXT as the value of a header of free text, a Subject."
  (let ((text (feed:one-line text)))
    (if (and (ascii-p text) (<= (length text) 200) (not (search "=?" text)))
        text
        (encoded-words text))))

(defun phrase (text)
  "TEXT as the name before an address, or a keyword."
  (let ((text (feed:one-line text)))
    (if (and (ascii-p text) (<= (length text) 200) (not (search "=?" text)))
        (if (cl-ppcre:scan "^[A-Za-z0-9]+(?: [A-Za-z0-9]+)*$" text)
            text
            (format nil "\"~A\"" (cl-ppcre:regex-replace-all "([\\\\\"])" text "\\\\\\1")))
        (encoded-words text))))

(defun url-header (url)
  "URL as the value of a header, what is not ASCII in it percent-encoded, or
NIL when it is too long for a line (998 octets)."
  (let ((url (with-output-to-string (out)
               (loop for octet across (utf-8 url)
                     do (if (< 32 octet 127)
                            (write-char (code-char octet) out)
                            (format out "%~2,'0X" octet))))))
    (and (<= (length url) 900) url)))

(defun date-header (time)
  "The universal time TIME as RFC 5322 writes it, in UTC."
  (multiple-value-bind (second minute hour day month year weekday)
      (decode-universal-time time 0)
    (format nil "~A, ~2,'0D ~A ~4,'0D ~2,'0D:~2,'0D:~2,'0D +0000"
            (nth weekday '("Mon" "Tue" "Wed" "Thu" "Fri" "Sat" "Sun"))
            day
            (nth (1- month) '("Jan" "Feb" "Mar" "Apr" "May" "Jun"
                              "Jul" "Aug" "Sep" "Oct" "Nov" "Dec"))
            year hour minute second)))

(defun address (name)
  "An address for the feed called NAME, of its own so that mail can be sorted
and scored by it, at a domain that never exists (RFC 2606), so that no reply
goes anywhere."
  (let ((slug (string-trim "-" (cl-ppcre:regex-replace-all "[^a-z0-9]+" (string-downcase name)
                                                           "-"))))
    (format nil "~A@feeds.invalid"
            (if (string= slug "") "feed" (subseq slug 0 (min 60 (length slug)))))))

;;; Messages

(defun html-message (&key key from subject date link feed-url tags html)
  "A message as octets: HTML, a whole document, from the feed called FROM.  KEY
names it in its Message-ID, LINK and FEED-URL are what it is of, and TAGS its
Keywords.  LINK, FEED-URL and TAGS may be NIL."
  (sb-ext:string-to-octets
   (format nil "From: ~A <~A>
Subject: ~A
Date: ~A
Message-ID: <~A@feeds.invalid>
~@[Archived-At: <~A>
~]~@[X-Feed-URL: ~A
~]~@[Keywords: ~{~A~^, ~}
~]MIME-Version: 1.0
Content-Type: text/html; charset=utf-8
Content-Transfer-Encoding: base64

~A
"
           (phrase from) (address from)
           (header-text subject)
           (date-header date)
           key
           (and link (url-header link))
           (and feed-url (url-header feed-url))
           (mapcar #'phrase tags)
           (cl-base64:usb8-array-to-base64-string
            (utf-8 html)
            :columns 76))
   :external-format :latin-1))

(defun octets-text (octets)
  "The number OCTETS as text, \"44 MB\"."
  (cond ((>= octets 1000000) (format nil "~D MB" (round octets 1000000)))
        ((>= octets 1000) (format nil "~D kB" (round octets 1000)))
        (t (format nil "~D B" octets))))

(defun item-html (item)
  "ITEM as an HTML document: its link, its author and its enclosures, then its
content.  Its relative links are relative to its link."
  (let ((link (feed:item-link item)))
    (format nil "<!DOCTYPE html>
<html><head><meta charset=\"utf-8\">~@[<base href=\"~A\">~]</head><body>
~@[<p>~{~A~^<br>~%~}</p>
~]~@[~A~]
</body></html>
"
            (and link (escape-html link))
            (append
             (and link
                  (list (format nil "<a href=\"~A\">~:*~A</a>" (escape-html link))))
             (and (feed:item-author item)
                  (list (format nil "By ~A" (escape-html (feed:item-author item)))))
             (loop for (url type octets) in (feed:item-enclosures item)
                   collect (format nil "Enclosure: <a href=\"~A\">~A</a>~@[ (~{~A~^, ~})~]"
                                   (escape-html url)
                                   (escape-html (enclosure-name url))
                                   (remove nil (list (and type (escape-html type))
                                                     (and octets (octets-text octets)))))))
            (feed:item-content item))))

(defun enclosure-name (url)
  "The file name that URL ends with, or URL when it ends with none."
  (or (cl-ppcre:register-groups-bind (name) ("^[^?#]*/([^/?#]+)(?:[?#].*)?$" url)
        name)
      url))

(defun item-message (item &key key from feed-url tags date)
  "ITEM, of the feed called FROM, as HTML-MESSAGE has it, dated DATE."
  (html-message :key key :from from :feed-url feed-url :tags tags :date date
                :link (feed:item-link item)
                :subject (or (feed:item-title item)
                             ;; Some feeds' items are content only.
                             (let ((text (feed:html-text (or (feed:item-content item) ""))))
                               (and (plusp (length text))
                                    (if (> (length text) 80)
                                        (format nil "~A..." (subseq text 0 77))
                                        text)))
                             (feed:item-link item)
                             "(no title)")
                :html (item-html item)))

;;; The Maildir
;;;
;;; A message's file is TIME.KEY.feeds, in cur/ followed by its flags,
;;; ":2,FS".  Dovecot knows a message by that name without the flags, and an
;;; IMAP message never changes, so a message replaced has another: hence TIME,
;;; that of its delivery, to the microsecond.

(defun native (maildir directory name)
  "The native name of the file NAME in DIRECTORY, \"cur\", of MAILDIR.  Not a
pathname's: a flag's comma and colon are a name's and type's to Lisp."
  (format nil "~A~A/~A" (uiop:native-namestring maildir) directory name))

(defun deliver (maildir key octets &key (flags "") (directory (if (string= flags "") "new" "cur")))
  "Deliver OCTETS, a message known by KEY, to MAILDIR, making it if need be,
with the IMAP flags FLAGS (\"S\" for seen), and return its file.  The message
appears there whole: it is written in tmp/ and then renamed."
  (dolist (directory '("tmp/" "new/" "cur/"))
    (ensure-directories-exist (uiop:subpathname maildir directory) :mode #o700))
  (let* ((name (multiple-value-bind (seconds microseconds) (sb-ext:get-time-of-day)
                 (format nil "~D_~6,'0D.~A.feeds" seconds microseconds key)))
         (temporary (native maildir "tmp" name))
         (file (native maildir directory
                       (if (string= directory "cur") (format nil "~A:2,~A" name flags) name))))
    (with-open-file (out (uiop:parse-native-namestring temporary)
                         :direction :output :if-exists :supersede
                         :element-type '(unsigned-byte 8))
      (write-sequence octets out))
    (sb-posix:rename temporary file)
    file))

(defun find-message (maildir key)
  "The file in MAILDIR of the message known by KEY, its directory, \"new\" or
\"cur\", and its flags, or NIL."
  (dolist (directory '("new" "cur"))
    (dolist (pathname (uiop:directory-files (uiop:subpathname maildir directory
                                                              :type :directory)))
      (let ((name (subseq (uiop:native-namestring pathname)
                          (length (native maildir directory "")))))
        (cl-ppcre:register-groups-bind (its-key flags)
            ("^\\d+_\\d+\\.([^.]+)\\.feeds(?::2,(.*))?$" name)
          (when (string= key its-key)
            (return-from find-message
              (values (native maildir directory name) directory (or flags "")))))))))

(defun delete-message (file)
  "Delete FILE, a message's, unless it has gone."
  (handler-case (sb-posix:unlink file)
    (sb-posix:syscall-error (condition)
      (unless (= (sb-posix:syscall-errno condition) sb-posix:enoent)
        (error condition)))))

(defun replace-message (maildir key octets)
  "Put OCTETS in the place of the message in MAILDIR known by KEY, with its
flags, and return its file, or NIL when there is none or it is marked deleted."
  (multiple-value-bind (old directory flags) (find-message maildir key)
    (when (and old (not (find #\T flags)))
      (prog1 (deliver maildir key octets :flags flags :directory directory)
        (delete-message old)))))
