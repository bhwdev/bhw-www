;;;; SPDX-FileCopyrightText: 2026  Ben H. W.<foss@bhw.name>
;;;; SPDX-License-Identifier: AGPL-3.0-or-later

(uiop:define-package #:bhw/feeds/database
  (:use #:common-lisp)
  (:import-from #:graph-db)
  (:local-nicknames (#:store #:bhw/store))
  (:export #:*database*
           #:feeds-directory
           #:open-database
           #:close-database

           #:find-source
           #:last-source
           #:save-source
           #:url-of
           #:etag-of
           #:last-modified-of
           #:checked-of
           #:succeeded-of
           #:failures-of

           #:entry-digest
           #:save-entry)
  (:documentation
   "The feeds' graph-db store, at <data-root>/feeds/store/: for each feed, how
its last poll went (a SOURCE vertex), and for each item ever delivered, what
tells it and its text (an ENTRY vertex), so that it is delivered once, also
after its message is deleted.  The items themselves are in the Maildir.

The package's name is part of the store: graph-db spells a stored symbol
with it.  Do not rename it."))

(in-package #:bhw/feeds/database)

(defvar *database* nil
  "The open store, or NIL before OPEN-DATABASE.")

(defun feeds-directory ()
  "<data-root>/feeds/, which holds the store, the list of feeds and the
Maildir."
  (uiop:subpathname (store:data-root) "feeds/"))

(defun open-database ()
  "Open the store, creating it when it does not exist yet."
  (close-database)
  (setf *database* (store:open-store :feeds (uiop:subpathname (feeds-directory) "store/"))))

(defun close-database ()
  "Close the store if it is open."
  (setf *database* (store:close-store *database*)))

;;; Schema

(graph-db:def-vertex source ()
  ((url           :accessor url-of           :type string :unique t)
   ;; The validators of the document last read whole, for a conditional GET.
   (etag          :accessor etag-of)
   (last-modified :accessor last-modified-of)
   ;; Universal times: of the last poll, and of the last that succeeded.
   (checked       :accessor checked-of)
   (succeeded     :accessor succeeded-of)
   ;; The polls that have failed since.
   (failures      :accessor failures-of))
  :feeds)

(graph-db:def-vertex entry ()
  ((key    :accessor key-of    :type string :unique t)
   (digest :accessor digest-of :type string))
  :feeds)

(defun find-source (url)
  "The SOURCE vertex of the feed at URL, or NIL before its first poll."
  (graph-db:unique-lookup *database* 'source 'url url))

(defun last-source ()
  "The SOURCE vertex of the feed polled last, or NIL when none ever was."
  (let ((last nil))
    (dolist (source (graph-db:map-vertices #'identity *database*
                                           :vertex-type 'source :collect-p t)
                    last)
      (when (or (null last) (> (checked-of source) (checked-of last)))
        (setf last source)))))

(defun save-source (url &key etag last-modified checked succeeded failures)
  "Record of the feed at URL what the keywords say, each in place of what was
recorded."
  (store:with-transaction (*database* :context "save-source")
    (let ((source (find-source url)))
      (if source
          (let ((copy (graph-db:copy source)))
            (setf (etag-of copy) (store:storable etag)
                  (last-modified-of copy) (store:storable last-modified)
                  (checked-of copy) checked
                  (succeeded-of copy) succeeded
                  (failures-of copy) failures)
            (graph-db:save copy))
          (make-source :url url
                       :etag (store:storable etag)
                       :last-modified (store:storable last-modified)
                       :checked checked
                       :succeeded succeeded
                       :failures failures))))
  nil)

(defun find-entry (key)
  (graph-db:unique-lookup *database* 'entry 'key key))

(defun entry-digest (key)
  "The digest of the item known by KEY as it was last delivered, or NIL when it
never was."
  (let ((entry (find-entry key)))
    (and entry (digest-of entry))))

(defun save-entry (key digest)
  "Record that the item known by KEY was delivered with the text of DIGEST."
  (store:with-transaction (*database* :context "save-entry")
    (let ((entry (find-entry key)))
      (if entry
          (let ((copy (graph-db:copy entry)))
            (setf (digest-of copy) digest)
            (graph-db:save copy))
          (make-entry :key key :digest digest))))
  nil)
