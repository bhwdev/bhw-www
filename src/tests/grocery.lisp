;;;; SPDX-FileCopyrightText: 2026  Ben H. W.<foss@bhw.name>
;;;; SPDX-License-Identifier: AGPL-3.0-or-later

(uiop:define-package #:bhw/tests/grocery
  (:use #:common-lisp)
  (:import-from #:cl-falsify #:defsuite #:deftest #:defexperiment #:expect #:expect-equal
                #:expect-signals #:with-factors)
  (:import-from #:clog-local #:put #:read-value #:value-text)
  (:import-from #:bhw/tests/test-utils
                #:with-temp-data-root #:generator #:below #:chance #:pick)
  (:import-from #:bhw/tests/local #:run-script #:as-sent)
  (:local-nicknames (#:catalogue #:bhw/grocery/catalogue)
                    (#:db #:bhw/grocery/database)
                    (#:live #:bhw/grocery/live)
                    (#:local #:bhw/grocery/local)
                    (#:pages #:bhw/grocery/pages)
                    (#:run #:bhw/grocery/run))
  (:documentation
   "Tests for the grocery list: amounts and how much to buy, a list from the
first item asked for to its closing, what the store keeps, the phones that come
back, and the shopping page, which the browser runs as the server does."))

(in-package #:bhw/tests/grocery)

(defsuite grocery)

(defmacro with-lists (() &body body)
  "Run BODY with an empty store of the grocery lists open."
  `(with-temp-data-root ()
     (unwind-protect (progn (db:open-database) (live:open-lists) ,@body)
       (live:close-lists)
       (db:close-database))))

;;; Amounts

(deftest amounts-read-and-written (:suite grocery)
  (loop for (text amount) in '(("2" 8) ("1.5" 6) ("1,5" 6) (".25" 1) ("1/2" 2) ("1 1/2" 6)
                               ("1½" 6) ("¼" 1) ("0" 0) (" 3 " 12) ("0.33" 1) ("999" 3996)
                               ("" nil) ("." nil) ("two" nil) ("-1" nil) ("1/0" nil)
                               ("1000" nil) ("2 2" nil) ("99999999999" nil))
        do (expect (equal amount (run:parse-amount text)) text))
  (loop for amount from 0 to 60
        do (expect-equal amount (run:parse-amount (run:amount-text amount))))
  (expect-equal "2 × bag of 5" (run:amount-of 8 "bag of 5"))
  (expect-equal "½" (run:amount-of 2 ""))
  (expect-equal '(8 4 2 2) (loop repeat 4 for a = 12 then b for b = (run:step-amount a -1)
                                 collect b))
  (expect-equal 4 (run:step-amount 2 1))
  (loop for (text initials) in '(("bw" "BW") (" DM " "DM") ("house" "HOUSE") ("b" nil)
                                 ("toolong" nil) ("b1" nil) ("" nil) (nil nil)
                                 ("<b>" nil))
        do (expect-equal initials (run:read-initials text))))

(deftest how-much-to-buy (:suite grocery)
  ;; the plan's examples: a jar stays one, six gallons become seven
  (expect-equal 4 (run:to-buy 4 1 0 10 4))
  (expect-equal 28 (run:to-buy 24 1 0 10 4))
  (expect (equal 24 (run:to-buy 24 1 0 0 4)) "no tolerance")
  (expect (equal 20 (run:to-buy 24 1 4 0 4)) "what is there already")
  (expect (equal 0 (run:to-buy 24 1 40 10 4)) "more than enough")
  (expect (equal 32 (run:to-buy 24 5/4 0 0 4)) "used more than asked, rounded up")
  (expect (equal 48 (run:to-buy 28 1 0 0 24)) "sold by the six")
  (expect (equal 4 (run:to-buy 2 1 0 10 4)) "half of one is one"))

(deftest buying-is-enough-and-in-packs
    (:suite grocery :trials (cl-falsify:trials-needed 1/100)
     :evidence (:max-failure-rate 1/100))
  (with-factors ((case (generator "a need"
                         (list (below 400) (/ (+ 50 (below 151)) 100) (below 200) (below 101)
                               (1+ (below 48)) (below 40)))))
    (destructuring-bind (asked correction stock tolerance pack more) case
      (let ((buy (run:to-buy asked correction stock tolerance pack)))
        (expect (integerp buy))
        (expect (zerop (mod buy pack)))
        (expect (>= (+ buy stock) (* asked correction)))
        (expect (<= buy (run:to-buy (+ asked more) correction stock tolerance pack))
                "never less for more asked")
        ;; and not more than a pack over the need with its tolerance
        (expect (< buy (+ pack (* (max 0 (- (* asked correction) stock))
                                  (/ (+ 100 tolerance) 100)))))))))

(deftest the-phone-reads-amounts-alike (:suite grocery)
  (let ((texts '("2" "1.5" "1,5" ".25" "." "1." "1/2" "1 1/2" "1  1/2" "1½" "2 ¾" "¼" "0" " 3 "
                 "0.33" "0.125" "999" "999.9" "1000" "" "two" "-1" "1/0" "2 2" "1/2/3" "1/2½"
                 "1.2.3" "99/1" "1.23456" "½½" "12 ")))
    (loop for text in texts
          for line in (run-script '(run:parse-amount)
                                  (format nil "~{print(JSON.stringify(f_parse_amount(~A)));~%~}"
                                          (mapcar #'value-text texts)))
          do (expect-equal (run:parse-amount text) (read-value line) :description text))))

;;; The day of the trip

(deftest the-day-of-the-next-trip (:suite grocery)
  (loop for date in '("2027-01-09" "2028-02-29" "2026-12-31")
        do (expect-equal date (run:time-date (run:date-time date) 0)))
  (dolist (date '("2027-02-29" "2027-04-31" "2027-13-01" "2027-00-10" "2027-1-9" "0002-01-09"
                  "" "2027-01-09 " nil 3))
    (expect-equal nil (run:date-time date) :description (prin1-to-string date)))
  (flet ((next (date today) (run::trip-after date today)))
    (expect-equal "2027-01-23" (next "2027-01-09" "2027-01-09"))
    (expect (equal "2027-01-23" (next "2027-01-09" "2027-01-08")) "shopped the day before")
    (expect (equal "2027-01-09" (next "2026-12-26" "2026-12-27")) "over the year's end")
    (expect (equal "2027-02-06" (next "2027-01-09" "2027-01-23")) "never a day gone by")
    (expect (equal nil (next nil "2027-01-09")) "none set"))
  (let ((run (sample-run)))
    (setf run (run:set-trip run "2027-01-09"))
    (expect-equal "2027-01-09" (getf run :trip))
    (expect-equal run (run:set-trip run "soon"))
    (expect-equal nil (getf (run:set-trip run nil) :trip))
    (expect-equal "2027-01-23"
                  (getf (run:next-run run (+ (run:date-time "2027-01-09") (* 12 60 60))) :trip))
    ;; a list stored before there was a day
    (remf run :trip)
    (expect-equal nil (getf (run:next-run run 5000) :trip))
    (expect-equal "2027-01-09" (getf (run:set-trip run "2027-01-09") :trip))
    (let ((closed (put run :phase :closed)))
      (expect-equal closed (run:set-trip closed "2027-01-09")))))

;;; A list

(defun milk () (catalogue:make-item "Milk, 2%" "dairy" :unit "gal"))

(defun sample-run ()
  (let ((run (run:new-run 1 1000)))
    (setf run (run:ask run "BW" "milk-2" 8)
          run (run:ask run "DM" "milk-2" 16)
          run (run:ask run "DM" "honey" 4)
          run (run:sign run "DM" 1100))
    run))

(deftest only-what-is-initialled-counts (:suite grocery)
  (let ((run (sample-run)))
    (expect-equal 16 (run:asked run "milk-2"))
    (expect-equal '(("DM" 16)) (run:askers run "milk-2"))
    (setf run (run:sign run "BW" 1200))
    (expect-equal 24 (run:asked run "milk-2"))
    (expect-equal '("milk-2" "honey") (run:asked-items run))
    ;; changed after initialling, it still counts
    (expect-equal 20 (run:asked (run:ask run "BW" "milk-2" 4) "milk-2"))
    (expect-equal 16 (run:asked (run:ask run "BW" "milk-2" nil) "milk-2"))
    (expect-equal 16 (run:asked (run:unsign run "BW") "milk-2"))
    ;; who has moved out leaves nothing
    (let ((left (run:remove-person run "DM")))
      (expect-equal '("BW") (mapcar #'first (run:people left)))
      (expect-equal '() (run:asks-of left "DM")))))

(deftest a-list-carries-over (:suite grocery)
  (let* ((run (run:sign (sample-run) "BW" 1200))
         (next (run:next-run run 5000)))
    (expect-equal 2 (getf next :number))
    (expect-equal :open (getf next :phase))
    (expect-equal (getf run :asks) (getf next :asks))
    (expect-equal '(("BW" nil) ("DM" nil)) (run:people next))
    (expect (equal '() (run:asked-items next)) "nothing counts before the initials")
    (expect-equal '() (getf next :stock))))

(defun closed-run (number asked stock got)
  "A closed list on which ASKED of milk was asked, there was STOCK, and GOT was
got."
  (let ((run (run:sign (run:ask (run:new-run number 0) "BW" "milk-2" asked) "BW" 1)))
    (setf run (run:set-stock run "milk-2" stock)
          run (run:start-shopping run (list (run:plan-line run (milk) '())) 2)
          run (run:with-shopping run (run:tick (run:shopping run) "milk-2" got "BW" 3)))
    (run:close-run run 4)))

(deftest the-correction-is-what-was-used (:suite grocery)
  (expect (equal 1 (run:correction "milk-2" 0 '())) "not measured yet")
  ;; asked 6 gallons, had none, got 7, none is left: 7 were used
  (let ((ran-out (closed-run 1 24 0 28)))
    (expect-equal 28/24 (run:correction "milk-2" 0 (list ran-out)))
    (expect (equal 20/24 (run:correction "milk-2" 8 (list ran-out))) "two are left")
    (expect (equal 1 (run:correction "milk-2" nil (list ran-out))) "not counted now")
    (expect (equal 1/2 (run:correction "milk-2" 28 (list ran-out))) "no less than a half")
    (expect (equal 2 (run:correction "milk-2" 0 (list (closed-run 1 4 0 40)))) "nor more than two")
    ;; two lists: 28 of 24, then 4 + 24 - 0 of 24
    (expect-equal 1 (run:correction "honey" 0 (list ran-out)))
    (expect-equal 52/48 (run:correction "milk-2" 0 (list (closed-run 2 24 4 24) ran-out)))
    ;; and that is what the check suggests
    (let ((run (run:set-stock (run:sign (run:ask (run:new-run 2 0) "BW" "milk-2" 24) "BW" 1)
                              "milk-2" 0)))
      (let ((line (run:plan-line run (milk) (list ran-out))))
        (expect-equal 117 (getf line :percent))
        (expect-equal 32 (getf line :suggested))
        (expect-equal 32 (getf line :buy)))
      (expect (equal 12 (getf (run:plan-line (run:revise run "milk-2" 12) (milk) (list ran-out))
                             :buy))
                    "what the check says goes"))))

(deftest the-phases-keep-their-changes (:suite grocery)
  (let* ((run (sample-run))
         (lines (run:plan-lines run (lambda (id)
                                      (catalogue:make-item id "dairy" :id id))
                                '()))
         (shopping (run:start-shopping run lines 2000)))
    (expect-equal '("milk-2" "honey") (mapcar (lambda (row) (getf row :item))
                                              (getf shopping :rows)))
    ;; nobody asks for more, initials or counts while it is shopped
    (expect-equal shopping (run:ask shopping "BW" "honey" 4))
    (expect-equal shopping (run:sign shopping "BW" 2100))
    (expect-equal shopping (run:set-stock shopping "honey" 4))
    (expect-equal shopping (run:remove-person shopping "DM"))
    ;; but a shopper adds what is thought of late, once
    (let ((late (run:add-late shopping (milk) 4 "BW")))
      (expect (equal shopping late) "it is on the list"))
    (let ((late (run:add-late shopping (catalogue:make-item "Candles" "other") 4 "BW")))
      (expect-equal 3 (length (getf late :rows)))
      (expect-equal 4 (getf (run:line-of late "candles") :buy)))
    ;; a start made by mistake is undone, and what was ticked stays
    (let* ((ticked (run:with-shopping shopping (run:tick (run:shopping shopping) "honey" 4
                                                         "BW" 2200)))
           (again (run:start-shopping (run:back-to-open ticked) lines 2300)))
      (expect-equal 4 (run:bought again "honey"))
      (expect-equal :open (getf (run:back-to-open ticked) :phase))
      ;; and a closed one stays closed
      (let ((closed (run:close-run ticked 3000)))
        (expect-equal :closed (getf closed :phase))
        (dolist (after (list (run:back-to-open closed) (run:close-run closed 4000)
                             (run:start-shopping closed lines 4000)
                             (run:ask closed "BW" "honey" 8)
                             (run:add-late closed (milk) 4 "BW")))
          (expect-equal closed after))))))

(deftest a-list-goes-through-its-stages (:suite grocery)
  (let* ((run (sample-run)) (all (run:sign run "BW" 1200))
         (lines (run:plan-lines all (constantly (milk)) '()))
         (final (run:start-shopping all lines 2000))
         (state (run:shopping final)))
    (expect-equal :asking (run:stage (run:new-run 1 0)))
    (expect-equal '("BW") (run:waiting run))
    (expect-equal :asking (run:stage run))
    (expect-equal :checking (run:stage all))
    (expect-equal :final (run:stage final))
    (expect-equal :checking (run:stage (run:back-to-open final)))
    (expect-equal :shopping (run:stage (run:with-shopping final (run:add-shopper state "BW"))))
    ;; whoever got something and left was shopping all the same
    (expect-equal :shopping
                  (run:stage (run:with-shopping final (run:tick state "milk-2" 4 "BW" 2100))))
    (expect-equal :asking (run:stage (run:next-run (run:close-run final 3000) 3000)))))

;;; Sharing the shopping

(defun shopping-of (items &optional (shoppers '("BW" "DM")))
  (list :run 1 :shoppers shoppers
        :rows (loop for item in items
                    collect (list :item item :shop "sams" :got nil :by nil :at 0
                                  :for nil :dealt 0 :aisle nil :aisle-shop nil :noted 0))))

(defun falls-to (state) (mapcar (lambda (row) (getf row :for)) (getf state :rows)))

(deftest the-way-is-shared-out (:suite grocery)
  (let* ((items '("a" "b" "c" "d" "e" "f")) (orders (list (list "sams" items)))
         (state (run:share-out (shopping-of items) orders 10)))
    (expect-equal '("BW" "BW" "BW" "DM" "DM" "DM") (falls-to state))
    ;; DM is done with the far end: what is left of BW's is halved, the part
    ;; further along for DM
    (dolist (item '("d" "e" "f")) (setf state (run:tick state item 4 "DM" 20)))
    (setf state (run:tick state "a" 4 "BW" 21))
    (let ((again (run:share-out state orders 30)))
      (expect-equal '("BW" "BW" "DM" "DM" "DM" "DM") (falls-to again)))
    ;; one alone gets it all; nobody shares nothing out
    (expect-equal '("BW" "BW") (falls-to (run:share-out (shopping-of '("a" "b") '("BW"))
                                                        '(("sams" ("a" "b"))) 1)))
    (expect-equal '(nil) (falls-to (run:share-out (shopping-of '("a") '())
                                                  '(("sams" ("a"))) 1)))))

(defun random-shopping (items)
  "ITEMS' rows as some phone may have them: drawn from the trial's seed."
  (list :run 1 :shoppers '()
        :rows (loop for item in items
                    collect (list :item item :shop (pick '("sams" "meijer" "none"))
                                  :got (and (chance 0.5) (below 3)) :by (pick '("BW" "DM"))
                                  :at (below 4) :for (pick '("BW" "DM" nil)) :dealt (below 4)
                                  :aisle (pick '("1" "2")) :aisle-shop "sams"
                                  :noted (below 4)))))

(deftest phones-come-back-in-any-order
    (:suite grocery :trials (cl-falsify:trials-needed 1/100)
     :evidence (:max-failure-rate 1/100))
  (with-factors ((states (generator "three phones' rows"
                           (loop repeat 3 collect (random-shopping '("a" "b" "c"))))))
    (destructuring-bind (a b c) states
      (flet ((merged (&rest states) (reduce #'run:merge-shopping states)))
        (expect-equal (merged a b) (merged b a))
        (expect-equal (merged a (merged b c)) (merged (merged a b) c))
        (expect-equal a (merged a a))
        (expect-equal (merged a b) (merged a b b))))))

(deftest a-tick-and-a-share-are-both-kept (:suite grocery)
  (let* ((start (shopping-of '("a" "b")))
         (ticked (run:tick start "a" 4 "BW" 50))
         (shared (run:hand-row start "a" "DM" 60))
         (row (run:row-of (run:merge-shopping shared ticked) "a")))
    (expect-equal 4 (getf row :got))
    (expect-equal "DM" (getf row :for))
    ;; two taps in a second: the second counts
    (let ((undone (run:tick ticked "a" nil "BW" 50)))
      (expect-equal nil (getf (run:row-of (run:merge-shopping ticked undone) "a") :got)))))

(deftest what-a-phone-sends-is-read-with-care (:suite grocery)
  (let ((state (run:tick (shopping-of '("a" "b") '()) "a" 4 "BW" 50)))
    (expect-equal state (run:read-shopping (read-value (value-text state)) 100))
    (expect (equal 40 (getf (run:row-of (run:read-shopping (as-sent state) 40) "a") :at))
                  "nothing is later than now")
    (flet ((with (&rest changes)
             (let ((row (run:row-of state "a")))
               (loop for (key value) on changes by #'cddr do (setf row (put row key value)))
               (length (getf (run:read-shopping (as-sent (put state :rows (list row))) 100)
                             :rows)))))
      (expect-equal 1 (with :got nil))
      (expect-equal 0 (with :got -1))
      (expect-equal 0 (with :got 100000))
      (expect-equal 0 (with :got "4"))
      (expect-equal 0 (with :shop "elsewhere"))
      (expect-equal 0 (with :item 3))
      (expect-equal 0 (with :aisle "1" :aisle-shop "elsewhere"))
      (expect-equal 0 (with :aisle "" :aisle-shop "sams"))
      (expect-equal 0 (with :aisle " 1" :aisle-shop "sams"))
      (expect-equal 0 (with :aisle (make-string 25 :initial-element #\a) :aisle-shop "sams")))
    (dolist (value (list nil 3 "x" '(1 2) '(":run" "1") '(":run" 1 ":rows" 3)))
      (expect-equal '() (getf (run:read-shopping value 100) :rows)))))

;;; The store, and a whole trip

(deftest the-printed-sheet (:suite grocery)
  (let ((items (catalogue:printed-items)))
    (expect (equal (length items)
                  (length (remove-duplicates items :key (lambda (item) (getf item :id))
                                                   :test #'equal)))
                  "no two items share an id")
    (expect (every (lambda (item) (cl-ppcre:scan "^[a-z0-9-]+$" (getf item :id))) items))
    (flet ((item (id) (find id items :key (lambda (item) (getf item :id)) :test #'equal)))
      (expect-equal "Milk, 2%" (getf (item "milk-2") :name))
      (expect-equal "gal" (getf (item "milk-2") :unit))
      (expect-equal "bag of 5" (getf (item "avocados") :unit))
      (expect-equal 0 (getf (item "bleach") :tolerance))
      (expect (getf (item "ice-cream-kind") :kind-p)))
    (expect-equal (butlast (mapcar #'first catalogue:*sections*))
                  (remove-duplicates (mapcar (lambda (item) (getf item :section)) items)
                                     :test #'equal))))

(defun ask-all (who &rest asks)
  (loop for (id amount) in asks do (live:change-run #'run:ask who id amount))
  (live:change-run #'run:sign who (get-universal-time)))

(deftest a-trip-from-end-to-end (:suite grocery)
  (with-lists ()
    (expect-equal 1 (getf (live:current-run) :number))
    (expect (equal nil (live:start-shopping)) "nothing is asked for")
    (let ((calls 0))
      (live:subscribe (lambda () (incf calls)))
      (live:subscribe (lambda () (error "gone")))
      (ask-all "BW" '("milk-2" 8) '("honey" 4) '("bleach" 4))
      (expect (= calls 4) "one for each change, whoever fails")
      (live:change-run #'run:ask "BW" "honey" 4)
      (expect (= calls 4) "none for no change"))
    (ask-all "DM" '("milk-2" 16))
    (expect (equal '(("milk-2" 28) ("bleach" 4) ("honey" 4))
                  (mapcar (lambda (line) (list (getf line :item) (getf line :buy)))
                          (live:plan)))
                  "by the sheet's sections")
    ;; the aisles order the way
    (live:set-place "honey" "sams" "aisle 12")
    (live:set-place "bleach" "sams" "4")
    (live:set-place "milk-2" "sams" "Dairy wall")
    (expect-equal '("4" "12" "Dairy wall") (live:places "sams"))
    (live:move-place "sams" "Dairy wall" -1)
    (expect-equal '("4" "Dairy wall" "12") (live:places "sams"))
    (expect (live:start-shopping))
    (expect-equal '("bleach" "milk-2" "honey") (second (assoc "sams" (live:orders) :test #'equal)))
    (expect (equal '("milk-2" "bleach" "honey") (second (assoc "meijer" (live:orders) :test #'equal)))
                  "by section where no place is known")
    ;; a shopper finds one elsewhere, and one not at all
    (let ((now (get-universal-time)))
      (live:change-shopping (lambda (state) (run:tick state "milk-2" 28 "BW" now)))
      (live:change-shopping (lambda (state) (run:move-row state "bleach" "meijer" "DM" now)))
      (live:change-shopping (lambda (state) (run:note-aisle state "bleach" "meijer" "aisle 9" now))))
    (expect-equal '("9") (live:places "meijer"))
    (expect-equal '(("sams" "4") ("meijer" "9")) (getf (live:find-item "bleach") :places))
    (let ((phone (run:shopping (live:current-run))))
      ;; one phone without a connection, past the closing
      (setf phone (run:tick phone "honey" 4 "DM" (get-universal-time)))
      (expect (live:close-run))
      (expect-equal 2 (getf (live:current-run) :number))
      (expect-equal 1 (getf (live:find-item "bleach") :misses))
      (expect (live:adopt (as-sent phone)) "it says what was got all the same")
      (expect-equal 4 (run:bought (live:past-run 1) "honey"))
      (expect (equal nil (live:adopt (as-sent phone))) "once"))
    ;; nothing else changes a closed list, in the store either
    (expect-signals error (db:save-run (put (live:past-run 1) :asks '())))
    ;; the next: nothing counts until it is initialled
    (expect-equal '() (live:plan))
    (ask-all "DM")
    (live:change-run #'run:set-stock "milk-2" 0)
    (expect-equal 16 (getf (first (live:plan)) :asked))
    ;; the second miss sends it to the other shop
    (live:change-run #'run:sign "BW" (get-universal-time))
    (live:start-shopping)
    (live:change-shopping (lambda (state) (run:move-row state "bleach" "meijer" "DM"
                                                        (get-universal-time))))
    (live:close-run)
    (expect-equal "meijer" (getf (live:find-item "bleach") :shop))
    ;; and it is all there when the store is opened again
    (let ((run (live:current-run)) (places (live:places "sams")))
      (live:close-lists)
      (db:close-database)
      (db:open-database)
      (live:open-lists)
      (expect-equal run (live:current-run))
      (expect-equal places (live:places "sams"))
      (expect-equal '(2 1) (mapcar (lambda (run) (getf run :number)) (live:past-runs))))))

(deftest items-are-made-once (:suite grocery)
  (with-lists ()
    (let ((count (length (live:items))) (ice (live:find-item "ice-cream-kind")))
      (expect-equal "ice-cream-vanilla" (getf (live:new-item " vanilla " nil ice) :id))
      (expect-equal "frozen" (getf (live:find-item "ice-cream-vanilla") :section))
      (expect-equal "ice-cream-vanilla" (getf (live:new-item "Ice Cream: Vanilla" "other") :id))
      (expect-equal "other" (getf (live:new-item "Candles" "no such section") :section))
      (expect-equal nil (live:new-item "  " "other"))
      (expect-equal nil (live:new-item "!?" "other"))
      (expect-equal nil (live:new-item "" "other" ice))
      (expect-equal (+ 2 count) (length (live:items)))
      ;; one that is no longer offered is when it is named
      (live:change-item "candles" :hidden t)
      (expect-equal '() (pages:matching-items "candles" nil))
      (live:new-item "candles" "other")
      (expect-equal 1 (length (pages:matching-items "candles" nil)))
      (expect-equal '("ice-cream-vanilla")
                    (mapcar (lambda (item) (getf item :id)) (pages:matching-items "" ice))))
    (expect-equal "12" (live:tidy-place " Aisle 12 "))
    (expect-equal nil (live:tidy-place "aisle"))
    (expect-equal 24 (length (live:tidy-place (make-string 90 :initial-element #\a))))))

;;; The pages

(defun part (id parts) (third (find id parts :key #'first :test #'equal)))

(deftest the-pages-say-what-there-is (:suite grocery)
  (with-lists ()
    (ask-all "BW" '("milk-2" 8))
    (live:change-run #'run:ask "DM" "honey" 6)
    (live:new-item "<script>x" "other")
    (live:change-run #'run:ask "BW" "script-x" 4)
    (let ((front (pages:front-parts '(:who "" :say nil))))
      (expect (search "href='/grocery/for/BW'>BW ✓" (part "gf-people" front)))
      (expect (search "href='/grocery/for/DM'>DM<" (part "gf-people" front)))
      (expect (search "from DM:" (part "gf-waiting" front)))
      (expect (search "Milk, 2%" (part "gf-list" front)))
      (expect (search "&lt;script&gt;x" (part "gf-list" front)))
      (expect (not (search "Honey" (part "gf-list" front))) "not initialled"))
    (let ((page '(:query "" :section "other" :kind nil :say nil :leaving nil)))
      (let ((member (pages:member-parts "DM" page)))
        (expect (search "data-do='less' data-arg='honey'" (part "gm-asks" member)))
        (expect (search "data-do='more' data-arg='honey'" (part "gm-asks" member)))
        (expect (search "data-do='drop' data-arg='honey'" (part "gm-asks" member)))
        (expect (search "id='gm-asks-honey' data-name='asks-honey'" (part "gm-asks" member)))
        (expect-equal "1½" (part "gm-asks-honey" member))
        ;; what is being typed stays as it is typed
        (flet ((typing (text) (pages:member-parts "DM" (put page :typing (list "honey" text)))))
          (expect-equal "1.50" (part "gm-asks-honey" (typing "1.50")))
          (expect-equal "" (part "gm-say" (typing "1.")))
          (expect (search "An amount is" (part "gm-say" (typing "two")))))
        (expect (search "Initial: DM" (part "gm-sign" member)))
        (expect (search "Remove" (part "gm-leave" (pages:member-parts "DM" (put page :leaving t)))))
        (expect (search "data-do='kind' data-arg='ice-cream-kind'" (part "gm-frozen" member))))
      (let ((found (part "gm-found" (pages:member-parts "DM" (put page :query "milk")))))
        (expect (search "Almond milk" found))
        (expect (search "something new" found)))
      (live:start-shopping)
      (let ((member (pages:member-parts "DM" page)))
        (expect (not (search "data-do" (part "gm-asks" member))) "no change while it is shopped")
        (expect-equal nil (part "gm-asks-honey" member))
        (expect-equal "" (part "gm-sign" member))))
    (live:back-to-open)
    (live:change-run #'run:set-stock "milk-2" 4)
    (let ((check (pages:check-parts '(:open "milk-2" :stock "" :buy "" :extra "" :say nil))))
      (expect (search "asked 2 (BW 2) · 1 in the kitchen · +10 %" (part "gc-reason" check)))
      (expect-equal "gr-sheet gr-up" (part "gc-sheet" check))
      (expect (search "1 × gal" (part "gc-list" check)))
      (expect (search "data-do='safety' data-arg='milk-2'" (part "gc-list" check))))
    ;; the day of the trip, as both pages have it
    (expect-equal "choose a day" (part "gf-trip-day" (pages:front-parts '())))
    (live:change-run #'run:set-trip "2027-01-09")
    (expect-equal "Sat 9 Jan 2027" (part "gf-trip-day" (pages:front-parts '())))
    (expect-equal "2027-01-09" (part "gm-trip" (pages:member-parts "DM" '(:query ""))))
    (expect-equal "0002-01-09" (part "gf-trip" (pages:front-parts '(:trip "0002-01-09"))))
    (let ((items (pages:items-parts '(:open "milk-2"))))
      (expect (search "gal · Sam&#39;s Club · +10 %" (part "gi-list" items))))
    ;; on paper
    (let ((run (live:current-run)))
      (let ((list (pages:list-html run (live:plan))))
        (expect (search "<h2>Sam&#39;s Club</h2><h3>Dairy</h3><ul><li" list))
        (expect-equal (length (cl-ppcre:all-matches "<ul>" list))
                      (length (cl-ppcre:all-matches "</ul>" list))))
      (expect (search "gr-long" (pages:blank-html)))))
  (expect-equal "Sun 27 Dec 2026" (pages:day-text (encode-universal-time 0 0 3 28 12 2026 0) 300)))

(deftest the-pages-say-how-far-the-list-is (:suite grocery)
  (with-lists ()
    (flet ((says (text now)
             ;; the three pages alike
             (loop for html in (list (part "gf-stage" (pages:front-parts '()))
                                     (part "gm-stage" (pages:member-parts "DM" '(:query "")))
                                     (part "gc-stage" (pages:check-parts '())))
                   do (expect (search text html) html)
                      (expect (search (format nil "aria-current='step'>~A<" now) html) html))))
      (ask-all "BW" '("milk-2" 8))
      (live:change-run #'run:ask "DM" "honey" 6)
      (says "Gathering individual lists for trip 1." "Gathering")
      (live:change-run #'run:set-trip "2027-01-09")
      (says "Gathering individual lists for trip 1 on Sat 9 Jan 2027." "Gathering")
      (live:change-run #'run:sign "DM" 10)
      (says "is in. The final check is next." "Final check")
      (live:start-shopping)
      (says "has finalized the combined list for trip 1 on Sat 9 Jan 2027." "Finalized")
      (live:change-shopping (lambda (state) (run:add-shopper state "BW")))
      (live:change-shopping (lambda (state) (run:tick state "honey" 4 "BW" 20)))
      (says "is ongoing, by BW: 1 of 2 got." "Shopping")
      (live:close-run)
      (says "Gathering individual lists for trip 2 on " "Gathering"))))

;;; The shopping page, on both sides

(defparameter *events*
  '((:click "tick" "milk-2") (:click "tick" "honey") (:click "undo" nil) (:click "all" nil)
    (:click "done" nil) (:click "open" "milk-2") (:click "open" "nothing") (:click "less" nil)
    (:click "more" nil) (:click "got" nil) (:input "amount" "1 1/2") (:input "amount" "x")
    (:input "amount" "0") (:key "Enter" nil "amount") (:click "move" "meijer") (:click "move" "none")
    (:click "move" "elsewhere") (:click "hand" "DM") (:click "hand" "XX")
    (:input "aisle" "12") (:input "aisle" "Dairy <wall>") (:click "aisle" nil)
    (:key "Enter" nil "aisle") (:key "Escape" nil "aisle") (:click "close" nil)
    (:click "finish" nil) (:input "other" "x") (:key "a" nil nil))
  "What a shopper may do, and what one may not.")

(defexperiment the-phone-does-as-the-server-does
    (:suite grocery :factors ((seed (loop for seed below 12 collect seed))))
  ;; the same events, one after the other, through the Lisp and through the
  ;; JavaScript made of it, and what the page shows after each
  (with-lists ()
    (ask-all "BW" '("milk-2" 8) '("honey" 4) '("bleach" 2))
    (live:set-place "honey" "sams" "12")
    (live:start-shopping)
    (live:change-shopping (lambda (state) (run:add-shopper (run:add-shopper state "BW") "DM")))
    (live:share-out)
    (let* ((random (sb-ext:seed-random-state seed))
           (events (loop repeat 25 collect (nth (random (length *events*) random) *events*)))
           (data (local:shop-data)) (state (run:shopping (live:current-run)))
           (page (local:shopping-page)) (now (get-universal-time))
           (expected '()))
      (flet ((environment (n) (list :path "/grocery/shop/BW" :now (+ now n) :offset 300)))
        (loop for event in events
              for n from 0
              do (destructuring-bind (after after-page &rest more)
                     (local:shop-update event state page data (environment n))
                   (declare (ignore more))
                   (setf state after page after-page))
                 (push (value-text (list state page (local:shop-view state page data
                                                                     (environment n))))
                       expected))
        (expect-equal
         (nreverse expected)
         (run-script
          '(local:shop-update local:shop-view)
          (format nil "let s=~A,p=~A;const d=~A;~{{const e=~A;const r=f_shop_update(~A,s,p,d,e);~
s=r[0];p=r[1];print(JSON.stringify([s,p,f_shop_view(s,p,d,e)]));}~%~}"
                  (value-text (run:shopping (live:current-run))) (value-text (local:shopping-page))
                  (value-text data)
                  (loop for event in events for n from 0
                        collect (value-text (environment n)) collect (value-text event)))))))))

(deftest what-the-page-says-of-its-connection (:suite grocery)
  (let ((cases '((t nil "") (t 5 "Last synced just now") (t 60 "Last synced 1 minute ago")
                 (t 150 "Last synced 2 minutes ago") (nil nil "No signal, not syncing")
                 (nil 720 "No signal, not syncing · last synced 12 minutes ago")
                 (nil 7200 "No signal, not syncing · last synced 2 hours ago")
                 (nil 200000 "No signal, not syncing · last synced 2 days ago"))))
    (loop for (online-p seconds text) in cases
          for line in (run-script '(local:shop-status)
                                  (format nil "~{print(JSON.stringify(f_shop_status(~A,~A)));~%~}"
                                          (loop for (online-p seconds) in cases
                                                collect (value-text online-p)
                                                collect (value-text seconds))))
          do (expect-equal text (local:shop-status online-p seconds))
             (expect-equal text (read-value line)))))

(deftest an-amount-is-typed-while-shopping (:suite grocery)
  (with-lists ()
    (ask-all "BW" '("milk-2" 8))
    (live:start-shopping)
    (let ((state (run:shopping (live:current-run))) (page (local:shopping-page)))
      (expect (getf page :all) "everyone's, to begin with")
      (flet ((do-events (&rest events)
               (dolist (event events)
                 (destructuring-bind (after after-page &rest more)
                     (local:shop-update event state page (local:shop-data)
                                        '(:path "/grocery/shop/BW" :now 9 :offset 0))
                   (declare (ignore more))
                   (setf state after page after-page))))
             (got () (getf (run:row-of state "milk-2") :got)))
        (do-events '(:click "open" "milk-2"))
        (expect-equal "2" (getf page :amount))
        (do-events '(:input "amount" "none") '(:click "got" nil))
        (expect-equal nil (got))
        (expect (search "An amount is" (getf page :say)))
        (expect (getf page :open) "the sheet stays")
        (do-events '(:input "amount" "12") '(:click "more" nil))
        (expect-equal "13" (getf page :amount))
        (do-events '(:input "amount" "6.5") '(:key "Enter" nil "amount"))
        (expect-equal 26 (got))
        (expect-equal nil (getf page :open))))))

(deftest the-shopping-page (:suite grocery)
  (with-lists ()
    (ask-all "BW" '("milk-2" 8) '("honey" 4))
    (flet ((view (path &optional (page (local:shopping-page)) (data (local:shop-data)))
             (local:shop-view (run:shopping (live:current-run)) page data
                              (list :path path :now 0 :offset 300))))
      (expect (search "Nothing is being shopped" (part "gl-notice" (view "/grocery/shop/BW"))))
      (expect (search "not on this phone" (part "gl-notice" (view "/grocery/shop/BW"
                                                                  (local:shopping-page) nil))))
      (live:start-shopping)
      (live:change-shopping (lambda (state) (run:add-shopper state "BW")))
      (expect (search "href='/grocery/shop/BW'" (part "gl-notice" (view "/grocery/shop"))))
      (let ((parts (view "/grocery/shop/BW")))
        (expect-equal "" (part "gl-notice" parts))
        (expect (search "2 left" (part "gl-list" parts)))
        (expect (search "2 × gal" (part "gl-list" parts))))
      ;; the page is told of another list by its version
      (let ((version (local:shop-version)))
        (live:change-shopping (lambda (state) (run:tick state "honey" 4 "BW" 1)))
        (expect (equal version (local:shop-version)) "a tick is not in the data")
        (live:set-place "honey" "sams" "12")
        (expect (not (equal version (local:shop-version))))
        (expect (search (local:shop-version) (local:shop-text)))))
    (loop for (path who) in '(("/grocery/shop/BW" "BW") ("/grocery/shop/bw/" "BW")
                              ("/grocery/shop" nil) ("/grocery/shop/B" nil)
                              ("/grocery/shop/B<W" nil) ("/grocery/shop/TOOLONG" nil))
          do (expect-equal who (local:shopper-in path)))))
