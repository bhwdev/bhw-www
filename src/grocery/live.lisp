;;;; SPDX-FileCopyrightText: 2026  Ben H. W.<foss@bhw.name>
;;;; SPDX-License-Identifier: AGPL-3.0-or-later

(uiop:define-package #:bhw/grocery/live
  (:use #:common-lisp)
  (:import-from #:bordeaux-threads)
  (:import-from #:cl-ppcre)
  (:local-nicknames (#:areas #:bhw/grocery/areas)
                    (#:catalogue #:bhw/grocery/catalogue)
                    (#:db #:bhw/grocery/database)
                    (#:run #:bhw/grocery/run))
  (:export #:open-lists #:close-lists
           #:current-run #:past-runs #:past-run #:revision
           #:items #:find-item #:places #:place-of #:plan #:orders
           #:change-run #:change-shopping
           #:new-item #:change-item #:tidy-place #:set-place #:move-place
           #:start-shopping #:back-to-open #:close-run #:share-out #:adopt
           #:subscribe #:unsubscribe)
  (:documentation
   "The list there is now, who is looking at it, and what is learned from it.

There is one list at a time (BHW/GROCERY/RUN), the items and the shops, kept
here and in the store: a change is made under one lock, stored, and then told
to every page's subscriber, a function of no arguments, in the thread that made
it; a page has it post the drawing to its own thread.  A subscriber that
signals an error is dropped.

What the shopping teaches: where an item stands, once a shopper notes it
\(LEARN-PLACES; until then BHW/GROCERY/AREAS has a guess); and after two trips on which the first shop has not had it, to
look in the second at once (LEARN-SHOPS)."))

(in-package #:bhw/grocery/live)

(defvar *run* nil "The list there is now.")
(defvar *items* '() "Every item, by name.")
(defvar *places* '() "(shop . places) of each shop, its areas among them.")
(defvar *revision* 0 "How many changes there have been.")

(defvar *lock* (bordeaux-threads:make-recursive-lock "grocery"))

(defvar *subscribers* '() "(id . function) of each page.")
(defvar *next-subscriber* 0)

(defun current-run () *run*)
(defun revision () *revision*)
(defun items () *items*)
(defun places (shop) (cdr (assoc shop *places* :test #'equal)))

(defun find-item (id)
  (find id *items* :key (lambda (item) (getf item :id)) :test #'equal))

(defun open-lists ()
  "Read the store, which is open, and make the first list if it has none."
  (setf *items* (db:all-items)
        *places* (loop for (shop) in catalogue:*shops*
                       collect (cons shop (areas:with-areas shop (db:shop-places shop))))
        *run* (or (db:last-run)
                  (db:save-run (run:new-run 1 (get-universal-time)))))
  (incf *revision*))

(defun close-lists ()
  (setf *run* nil *items* '() *places* '() *subscribers* '()))

;;; Subscribers

(defun subscribe (function)
  "Have FUNCTION called after every change.  Returns what UNSUBSCRIBE takes."
  (bordeaux-threads:with-recursive-lock-held (*lock*)
    (let ((id (incf *next-subscriber*)))
      (push (cons id function) *subscribers*)
      id)))

(defun unsubscribe (id)
  (bordeaux-threads:with-recursive-lock-held (*lock*)
    (setf *subscribers* (remove id *subscribers* :key #'car))))

(defun notify ()
  (dolist (subscriber (bordeaux-threads:with-recursive-lock-held (*lock*)
                        (copy-list *subscribers*)))
    (handler-case (funcall (cdr subscriber))
      (error () (unsubscribe (car subscriber))))))

(defmacro changing (&body body)
  "Run BODY, which changes things and is true if it did, holding the lock; then
tell the pages.  Returns BODY's value."
  `(let ((changed (bordeaux-threads:with-recursive-lock-held (*lock*)
                    (let ((changed (progn ,@body)))
                      (when changed (incf *revision*))
                      changed))))
     (when changed (notify))
     changed))

;;; Changes

(defun put-run (run)
  "Make RUN the list, stored.  Returns NIL when it was already."
  (unless (equal run *run*)
    (db:save-run run)
    (setf *run* run)))

(defun change-run (function &rest arguments)
  "Make the list what FUNCTION, one of BHW/GROCERY/RUN's, makes of it with
ARGUMENTS."
  (changing (put-run (apply function *run* arguments))))

(defun put-items (items)
  "Store ITEMS, changed or new, and have them among the items."
  (when items
    (db:save-items items)
    (setf *items* (db:all-items))))

(defun change-item (id &rest facts)
  "Give the item ID each of FACTS, a plist."
  (changing
    (let* ((item (find-item id)) (changed item))
      (when item
        (loop for (key value) on facts by #'cddr
              do (setf changed (clog-local:put changed key value)))
        (unless (equal item changed)
          (put-items (list changed)))))))

(defparameter *max-items* 2000)

(defun bounded-name (text)
  "TEXT on one line, without what is around it, and at most 60 characters."
  (let ((name (string-trim " " (cl-ppcre:regex-replace-all "\\s+" (or text "") " "))))
    (string-trim " " (subseq name 0 (min 60 (length name))))))

(defun item-called (name)
  "The item, not a kind of them, whose name is NAME but for case, accents,
spacing and punctuation (CATALOGUE:NAME-KEY), or NIL."
  (let ((key (catalogue:name-key name)))
    (find-if (lambda (item)
               (and (not (getf item :kind-p))
                    (string= key (catalogue:name-key (getf item :name)))))
             *items*)))

(defun free-id (name)
  "An id for a new item called NAME that no item has: its slug, with a number
from 2 when that is taken by one of another name (\"cheese-1-2\" for \"Cheese 1\"
beside \"Cheese, 1%\"), and \"item\" for the slug of a name without a Latin
letter or a digit."
  (let* ((slug (catalogue:slug name))
         (base (if (string= slug "") "item" slug)))
    (if (find-item base)
        (loop for number from 2
              for id = (format nil "~A-~D" base number)
              unless (find-item id) return id)
        base)))

(defun new-item (name section &optional kind)
  "The item called NAME (ITEM-CALLED), in SECTION if it is new, or of the kind
of items KIND (\"vanilla\" of Ice cream), made when there is none.  NIL for no
name."
  (let ((made nil)
        (name (if kind
                  (let ((which (bounded-name name)))
                    (if (string= (catalogue:name-key which) "")
                        ""
                        (bounded-name (format nil "~A, ~A" (getf kind :name) which))))
                  (bounded-name name))))
    (changing
      (let ((known (item-called name)))
        (cond ((string= (catalogue:name-key name) "") nil)
              (known (setf made known)
                     (when (getf known :hidden)
                       (change-item (getf known :id) :hidden nil)
                       (setf made (find-item (getf known :id)))))
              ((>= (length *items*) *max-items*) nil)
              (t (setf made (catalogue:make-item
                             name (cond (kind (getf kind :section))
                                        ((assoc section catalogue:*sections* :test #'equal)
                                         section)
                                        (t "other"))
                             :id (free-id name)))
                 (put-items (list made))))))
    made))

;;; Where things stand

(defun aisle-number (place)
  "The number that PLACE is or starts with, or NIL."
  (and (plusp (length place)) (digit-char-p (char place 0))
       (parse-integer place :junk-allowed t)))

(defun tidy-place (text)
  "TEXT as a place in a shop: \"12\" for \"aisle 12\"; NIL for none."
  (let ((place (string-trim " " (cl-ppcre:regex-replace
                                 "(?i)^\\s*aisle\\b" (bounded-name text) ""))))
    (and (string/= place "") (string-trim " " (subseq place 0 (min 24 (length place)))))))

(defun with-place (place places &optional near)
  "PLACES, in order, with PLACE among them: a numbered aisle before the first of
a higher number, else after the last with one; any other, or the first with a
number, after NEAR, where what stands there was thought to be; at the end when
that is no place."
  (if (member place places :test #'string-equal)
      places
      (let* ((number (aisle-number place))
             (higher (and number (position-if (lambda (other)
                                                (let ((n (aisle-number other)))
                                                  (and n (> n number))))
                                              places)))
             (after (or (and number (position-if #'aisle-number places :from-end t))
                        (position near places :test #'equal)))
             (at (or higher (if after (1+ after) (length places)))))
        (append (subseq places 0 at) (list place) (nthcdr at places)))))

(defun place-of (item shop)
  "Where ITEM stands in SHOP: as noted, or else the area it should be in."
  (or (second (assoc shop (getf item :places) :test #'equal))
      (areas:area-of item shop)))

(defun put-places (shop places)
  (unless (equal places (places shop))
    (db:save-shop-places shop places)
    (setf *places* (substitute (cons shop places) shop *places*
                               :key #'car :test #'equal))))

(defun set-place (id shop text)
  "Record that the item ID stands at the place TEXT in SHOP; at no known one for
an empty TEXT."
  (changing
    (let ((item (find-item id)) (place (tidy-place text)))
      (when (and item (assoc shop *places* :test #'equal))
        (when place
          (put-places shop (with-place place (places shop) (place-of item shop)))
          ;; As it was spelled first.
          (setf place (find place (places shop) :test #'string-equal)))
        (let ((others (remove shop (getf item :places) :key #'first :test #'equal)))
          (change-item id :places (if place (append others (list (list shop place))) others))
          t)))))

(defun move-place (shop place delta)
  "Have PLACE come DELTA places later in SHOP."
  (changing
    (let* ((places (copy-list (places shop)))
           (from (position place places :test #'equal))
           (to (and from (+ from delta))))
      (when (and to (< -1 to (length places)))
        (rotatef (nth from places) (nth to places))
        (put-places shop places)))))

(defun orders (&optional (lines (getf *run* :lines)))
  "The items of LINES as (shop items) for each shop, in the order one comes by
them there, from the near end to the far one."
  (loop for (shop) in catalogue:*shops*
        collect
        (let ((places (places shop)))
          (list shop
                (mapcar #'cdr
                        (stable-sort
                         (loop for line in lines
                               for id = (getf line :item)
                               for place = (place-of (find-item id) shop)
                               collect (cons (or (position place places :test #'equal)
                                                 (length places))
                                             id))
                         #'< :key #'car))))))

(defun learn-places (before after)
  "Record the places that the rows AFTER note and BEFORE did not."
  (dolist (row after)
    (let ((was (find (getf row :item) before
                     :key (lambda (row) (getf row :item)) :test #'equal)))
      (when (and (getf row :aisle)
                 (> (getf row :noted) (if was (getf was :noted) 0)))
        (set-place (getf row :item) (getf row :aisle-shop) (getf row :aisle))))))

(defun learn-shops (run)
  "Count for each item of RUN, which is closed, that its first shop has not had
it, and have it looked for in the next one after the second time."
  (put-items
   (loop for row in (getf run :rows)
         for item = (find-item (getf row :item))
         for first-p = (and item (equal (getf item :shop) catalogue:*first-shop*))
         for misses = (cond ((not first-p) 0)
                            ((not (equal (getf row :shop) catalogue:*first-shop*))
                             (1+ (getf item :misses)))
                            ((getf row :got) 0)
                            (t (getf item :misses)))
         when (and item (/= misses (getf item :misses)))
           collect (if (>= misses 2)
                       (clog-local:put (clog-local:put item :misses 0)
                                       :shop (first (second catalogue:*shops*)))
                       (clog-local:put item :misses misses)))))

;;; The list's life

(defun past-runs () (db:runs-before (getf *run* :number)))

(defun past-run (number)
  "The closed list NUMBER, or NIL."
  (let ((run (db:find-run number)))
    (and run (eq (getf run :phase) :closed) run)))

(defun plan ()
  "What is to be bought: BHW/GROCERY/RUN:PLAN-LINE for each item, by section
and name."
  (let ((sections (mapcar #'first catalogue:*sections*))
        (lines (run:plan-lines *run* #'find-item
                               (db:runs-before (getf *run* :number) 8))))
    (stable-sort (sort lines #'string-lessp :key (lambda (line) (getf line :name)))
                 #'< :key (lambda (line)
                            (or (position (getf line :section) sections :test #'equal)
                                (length sections))))))

(defun start-shopping ()
  (changing
    (let ((lines (plan)))
      (and lines (put-run (run:start-shopping *run* lines (get-universal-time)))))))

(defun back-to-open () (change-run #'run:back-to-open))

(defun close-run ()
  "Close the list, and open the next one."
  (changing
    (let* ((now (get-universal-time)) (closed (run:close-run *run* now)))
      (when (put-run closed)
        (learn-shops closed)
        (put-run (run:next-run closed now))))))

(defun change-shopping (function)
  "Make the shopping what FUNCTION makes of it."
  (changing
    (let* ((run *run*) (state (funcall function (run:shopping run))))
      (when (put-run (run:with-shopping run state))
        (learn-places (getf run :rows) (getf *run* :rows))
        t))))

(defun share-out ()
  (change-shopping (lambda (state)
                     (run:share-out state (orders) (get-universal-time)))))

(defparameter *late* (* 24 60 60)
  "For how many seconds after a list is closed a phone that was without a
connection may still say what was got.")

(defun adopt (value)
  "Take in the shopping VALUE, which a page that comes back sends
\(BHW/GROCERY/RUN:READ-SHOPPING): into the list it is of, if that is being
shopped, or was closed only just now."
  (let* ((now (get-universal-time)) (theirs (run:read-shopping value now)))
    (when theirs
      (changing
        (let ((number (getf theirs :run)))
          (if (= number (getf *run* :number))
              (change-shopping (lambda (state) (run:merge-shopping state theirs)))
              (let ((run (and (= number (1- (getf *run* :number))) (past-run number))))
                (when (and run (< (- now (getf run :closed)) *late*))
                  (let ((merged (run:with-shopping
                                 run (run:merge-shopping (run:shopping run) theirs))))
                    (unless (equal merged run)
                      (db:save-run merged)
                      t))))))))))
