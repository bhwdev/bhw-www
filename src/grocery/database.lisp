;;;; SPDX-FileCopyrightText: 2026  Ben H. W.<foss@bhw.name>
;;;; SPDX-License-Identifier: AGPL-3.0-or-later

(uiop:define-package #:bhw/grocery/database
  (:use #:common-lisp)
  (:import-from #:graph-db)
  (:local-nicknames (#:store #:bhw/store)
                    (#:catalogue #:bhw/grocery/catalogue))
  (:export #:*database* #:open-database #:close-database
           #:all-items #:save-items
           #:shop-places #:save-shop-places
           #:find-run #:last-run #:runs-before #:save-run)
  (:documentation
   "The grocery lists' graph-db store, at <data-root>/grocery/store/: an ITEM
vertex for each thing the household buys, a SHOP vertex for each shop, with the
places in it in the order one comes by them, and a RUN vertex for each list
\(BHW/GROCERY/RUN), whole.  A list is written again at every change; graph-db
uses the space of the last version again.

A list that is closed is not changed any more, but for its rows, by a phone
that comes back late (SAVE-RUN).

The package's name is part of the store: graph-db spells a stored symbol with
it.  Do not rename it."))

(in-package #:bhw/grocery/database)

(defvar *database* nil
  "The open store, or NIL before OPEN-DATABASE.")

(graph-db:def-vertex item ()
  ((item-id   :accessor item-id-of   :type string :unique t)
   (name      :accessor name-of)
   (unit      :accessor unit-of)
   (section   :accessor section-of)
   (shop      :accessor shop-of)
   (places    :accessor places-of)
   (tolerance :accessor tolerance-of)
   (pack      :accessor pack-of)
   (misses    :accessor misses-of)
   (hidden    :accessor hidden-of)
   (kind-p    :accessor kind-p-of))
  :grocery)

(graph-db:def-vertex shop ()
  ((shop-id :accessor shop-id-of :type string :unique t)
   (places  :accessor places-of))
  :grocery)

(graph-db:def-vertex run ()
  ((run-number :accessor run-number-of :type integer :unique t)
   (state      :accessor state-of))
  :grocery)

;;; Items

(defun item-plist (vertex)
  (list :id (item-id-of vertex) :name (name-of vertex) :unit (unit-of vertex)
        :section (section-of vertex) :shop (shop-of vertex) :places (places-of vertex)
        :tolerance (tolerance-of vertex) :pack (pack-of vertex)
        :misses (misses-of vertex) :hidden (hidden-of vertex) :kind-p (kind-p-of vertex)))

(defun all-items ()
  "Every item, a plist of BHW/GROCERY/CATALOGUE's, by name."
  (sort (graph-db:map-vertices #'item-plist *database* :vertex-type 'item :collect-p t)
        #'string-lessp :key (lambda (item) (getf item :name))))

(defun save-items (items)
  "Store ITEMS, each in place of the one of its id if there is one, all or none."
  (let ((items (store:storable items)))
    (store:with-transaction (*database* :context "save-items")
      (dolist (item items)
        (destructuring-bind (&key id name unit section shop places tolerance pack misses
                               hidden kind-p)
            item
          (let ((stored (graph-db:unique-lookup *database* 'item 'item-id id)))
            (if stored
                (let ((copy (graph-db:copy stored)))
                  (setf (name-of copy) name (unit-of copy) unit (section-of copy) section
                        (shop-of copy) shop (places-of copy) places
                        (tolerance-of copy) tolerance (pack-of copy) pack
                        (misses-of copy) misses (hidden-of copy) hidden
                        (kind-p-of copy) kind-p)
                  (graph-db:save copy))
                (make-item :item-id id :name name :unit unit :section section :shop shop
                           :places places :tolerance tolerance :pack pack :misses misses
                           :hidden hidden :kind-p kind-p)))))))
  nil)

;;; Shops

(defun shop-places (id)
  "The places of the shop ID, strings, in the order one comes by them."
  (let ((shop (graph-db:unique-lookup *database* 'shop 'shop-id id)))
    (and shop (places-of shop))))

(defun save-shop-places (id places)
  (let ((places (store:storable places)))
    (store:with-transaction (*database* :context "save-shop-places")
      (let ((shop (graph-db:unique-lookup *database* 'shop 'shop-id id)))
        (if shop
            (let ((copy (graph-db:copy shop)))
              (setf (places-of copy) places)
              (graph-db:save copy))
            (make-shop :shop-id id :places places)))))
  nil)

;;; Lists

(defun run-vertex (number)
  (graph-db:unique-lookup *database* 'run 'run-number number))

(defun find-run (number)
  "The list NUMBER, or NIL."
  (let ((vertex (and (integerp number) (run-vertex number))))
    (and vertex (state-of vertex))))

(defun last-run ()
  "The list of the highest number, or NIL when there is none."
  (let ((numbers (graph-db:map-vertices #'run-number-of *database*
                                        :vertex-type 'run :collect-p t)))
    (and numbers (find-run (reduce #'max numbers)))))

(defun runs-before (number &optional limit)
  "The lists before NUMBER, the last first, at most LIMIT of them."
  (loop for n from (1- number) downto 1
        for run = (find-run n)
        while (or (null limit) (>= (decf limit) 0))
        when run collect run))

(defun but-rows (run)
  (loop for (key value) on run by #'cddr
        unless (eq key :rows) append (list key value)))

(defun save-run (run)
  "Store RUN, in place of the list of its number if there is one.  An error
when that is closed, unless only its rows are others."
  (let* ((run (store:storable run)) (number (getf run :number)))
    (store:with-transaction (*database* :context "save-run")
      (let ((stored (run-vertex number)))
        (cond ((null stored) (make-run :run-number number :state run))
              ((and (eq (getf (state-of stored) :phase) :closed)
                    (not (equal (but-rows (state-of stored)) (but-rows run))))
               (error "The grocery list ~D is closed." number))
              (t (let ((copy (graph-db:copy stored)))
                   (setf (state-of copy) run)
                   (graph-db:save copy)))))))
  run)

;;; Opening

(defun open-database ()
  "Open the store, creating it, with the items of the printed sheet, when it
does not exist yet."
  (close-database)
  (setf *database* (store:open-store :grocery (uiop:subpathname (store:data-root)
                                                                "grocery/store/")))
  (unless (all-items)
    (save-items (catalogue:printed-items)))
  *database*)

(defun close-database ()
  "Close the store if it is open."
  (setf *database* (store:close-store *database*)))
