;;;; SPDX-FileCopyrightText: 2026  Ben H. W.<foss@bhw.name>
;;;; SPDX-License-Identifier: AGPL-3.0-or-later

(uiop:define-package #:bhw/feeds/subscriptions
  (:use #:common-lisp)
  (:import-from #:cl-ppcre)
  (:export #:subscription
           #:make-subscription
           #:subscription-url
           #:subscription-title
           #:subscription-tags
           #:parse-subscriptions)
  (:documentation
   "The list of feeds: an Org file as the Emacs package elfeed-org reads it,
so that one file serves both."))

(in-package #:bhw/feeds/subscriptions)

(defstruct subscription
  "A feed to follow: its URL, the TITLE the list gives it, or NIL, and its
TAGS, the outermost heading's first."
  url title tags)

(defun heading-feed (text)
  "The URL and title of the feed that TEXT, a heading's, names, or NIL: a bare
URL, or an Org link to one, whose description is the title."
  (cl-ppcre:register-groups-bind (target title url)
      ("^(?:\\[\\[(https?://[^\\]\\s]+)\\](?:\\[([^\\]]*)\\])?\\]|(https?://\\S+))" text)
    (values (or target url) (and (plusp (length title)) title))))

(defun parse-subscriptions (text)
  "The SUBSCRIPTIONs in TEXT, an Org document: each heading that is a URL, or
a link to one, under a heading tagged :elfeed:.  A feed has its heading's tags
and those of the headings above it, but for that one.  A URL listed twice is
one feed, with the tags of its first heading."
  (let ((above '())                     ; (level . tags) of the headings open here
        (subscriptions '()))
    (dolist (line (cl-ppcre:split "\\r?\\n" text))
      (cl-ppcre:register-groups-bind (stars heading tags)
          ("^(\\*+)\\s+(.*?)(?:\\s+:(\\S+):)?\\s*$" line)
        (let ((level (length stars)))
          (setf above (cons (cons level (and tags (cl-ppcre:split ":" tags)))
                            (member level above :key #'car :test #'>)))
          (let ((tags (remove-duplicates (loop for (nil . tags) in (reverse above)
                                               append tags)
                                         :test #'string= :from-end t)))
            (when (member "elfeed" tags :test #'string=)
              (multiple-value-bind (url title) (heading-feed heading)
                (when url
                  (push (make-subscription :url url :title title
                                           :tags (remove "elfeed" tags :test #'string=))
                        subscriptions))))))))
    (remove-duplicates (nreverse subscriptions)
                       :key #'subscription-url :test #'string= :from-end t)))
