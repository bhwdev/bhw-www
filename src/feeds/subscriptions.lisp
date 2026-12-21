;;;; SPDX-FileCopyrightText: 2026  Ben H. W.<foss@bhw.name>
;;;; SPDX-License-Identifier: AGPL-3.0-or-later

(uiop:define-package #:bhw/feeds/subscriptions
  (:use #:common-lisp)
  (:export #:subscription
           #:make-subscription
           #:subscription-url
           #:subscription-title
           #:subscription-tags
           #:parse-subscriptions)
  (:documentation
   "The list of feeds: s-expressions, which the laptop's Emacs reads too
(guix.org's Feeds, in bhw-rig).  An entry is a feed, its URL or (feed URL
TITLE), or a group of entries, (group NAME (TAG ...) ENTRY ...)."))

(in-package #:bhw/feeds/subscriptions)

(defstruct subscription
  "A feed to follow: its URL, the TITLE the list gives it, or NIL, and its
TAGS, the outermost group's first."
  url title tags)

(defun parse-subscriptions (text)
  "The SUBSCRIPTIONs of TEXT, the list: every feed in it, in its order, with
the tags of the groups it is in, the outermost's first.  A URL listed twice
is one feed, as it is first.  Nothing in TEXT is evaluated.  An error when
it does not read whole, or has an entry that is neither a feed nor a group."
  (let ((subscriptions '()))
    (labels ((proper-list-p (object)
               (and (listp object) (null (cdr (last object)))))
             (walk (entry tags)
               (cond ((stringp entry)
                      (push (make-subscription :url entry :tags tags) subscriptions))
                     ((and (proper-list-p entry) (eq (first entry) 'feed)
                           (stringp (second entry))
                           (or (null (cddr entry))
                               (and (stringp (third entry)) (null (cdddr entry)))))
                      (push (make-subscription :url (second entry)
                                               :title (and (plusp (length (third entry)))
                                                           (third entry))
                                               :tags tags)
                            subscriptions))
                     ((and (proper-list-p entry) (eq (first entry) 'group)
                           (stringp (second entry))
                           (cddr entry)
                           (proper-list-p (third entry))
                           (every #'symbolp (third entry)))
                      (let ((tags (remove-duplicates
                                   (append tags (mapcar (lambda (tag)
                                                          (string-downcase (symbol-name tag)))
                                                        (third entry)))
                                   :test #'string= :from-end t)))
                        (dolist (child (cdddr entry))
                          (walk child tags))))
                     (t (error "Not a feed or a group: ~S" entry)))))
      (with-input-from-string (in text)
        (with-standard-io-syntax
          (let ((*read-eval* nil)
                (*package* (find-package '#:bhw/feeds/subscriptions)))
            (loop for entry = (read in nil in)
                  until (eq entry in)
                  do (walk entry '()))))))
    (remove-duplicates (nreverse subscriptions)
                       :key #'subscription-url :test #'string= :from-end t)))
