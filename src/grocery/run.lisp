;;;; SPDX-FileCopyrightText: 2026  Ben H. W.<foss@bhw.name>
;;;; SPDX-License-Identifier: AGPL-3.0-or-later

(uiop:define-package #:bhw/grocery/run
  (:use #:common-lisp)
  (:import-from #:cl-ppcre)
  (:import-from #:clog-local
                #:define-local-function #:put #:cat #:field #:fields #:trim #:value-text
                #:whole-number)
  (:local-nicknames (#:catalogue #:bhw/grocery/catalogue))
  (:export #:*most* #:amount-text #:amount-of #:parse-amount #:step-amount #:read-initials
           #:new-run #:next-run
           #:date-time #:time-date #:set-trip
           #:people #:person-p #:signed-p #:add-person #:remove-person #:sign #:unsign
           #:ask #:asks-of #:askers #:asked #:asked-items
           #:set-stock #:stock-of #:revise #:revised-of
           #:to-buy #:correction #:plan-line #:plan-lines
           #:start-shopping #:back-to-open #:close-run #:add-late
           #:line-of #:bought #:waiting #:stage
           #:shopping #:with-shopping #:add-shopper #:remove-shopper
           #:row-of #:tick #:move-row #:hand-row #:note-aisle #:last-by #:share-out
           #:merge-shopping #:read-shopping)
  (:documentation
   "One grocery list, from the first item asked for to the last one bought, and
what each thing done to it makes of it: functions from a list to a list.  The
store keeps what they return (BHW/GROCERY/DATABASE) and the pages show it.

A list is a plist, called a run, as LIST is taken:
  :NUMBER   1 for the first
  :PHASE    :OPEN while the household asks, :SHOPPING, then :CLOSED for good
  :OPENED :STARTED :CLOSED  universal times, or NIL
  :TRIP     the day of the shopping, \"2027-01-09\", or NIL (or not there, in a
            list older than this) while none is set
  :PEOPLE   a list of (initials signed), SIGNED the universal time at which
            they put their initials to what they ask for, or NIL
  :ASKS     a list of (item initials amount)
  :STOCK    a list of (item amount), what the final check found in the kitchen
  :REVISED  a list of (item amount), what it says to buy whatever was asked
  :LINES    from :SHOPPING on, what is to be bought, as PLAN-LINE has it: a copy,
            so that a closed list stays as it was when items change
  :SHOPPERS initials
  :ROWS     how far the shopping is, below

An item is its id here (BHW/GROCERY/CATALOGUE).  An amount is an integer, in
quarters of the item's unit: the browser's half of this has no fractions.

What people asked for last time is there again on the next list (NEXT-RUN),
and counts once they have put their initials to it (SIGN).

The shopping is what two phones change at once, now and then without a
connection: (:RUN number :SHOPPERS initials :ROWS rows), a row for each item to
buy.  A row is a plist:
  :ITEM
  :SHOP :GOT :BY :AT      the shop it is to be found in, or \"none\" once neither
                          has it; the amount got, or NIL; who said so and when
  :FOR :DEALT             the shopper it falls to, or NIL, and since when
  :AISLE :AISLE-SHOP :NOTED  where it was found to stand, in which shop, and when
Each of the three has a time of its own, and of two versions of a row the later
of each is taken (MERGE-SHOPPING): so the phones may come back in any order."))

(in-package #:bhw/grocery/run)

;;; Amounts

(defparameter *most* (* 4 999) "The largest amount.")

(define-local-function amount-text (amount)
  "AMOUNT, quarters, as \"2\", \"1½\" or \"¼\"."
  (let ((whole (floor amount 4)) (part (mod amount 4)))
    (cat (if (and (zerop whole) (plusp part)) "" whole)
         (nth part '("" "¼" "½" "¾")))))

(define-local-function amount-of (amount unit)
  "AMOUNT of something counted in UNIT, as \"2 × bag of 5\"."
  (if (equal unit "")
      (amount-text amount)
      (cat (amount-text amount) " × " unit)))

(define-local-function step-amount (amount delta)
  "AMOUNT one more (DELTA 1) or one less (-1): the least is a half."
  (if (plusp delta)
      (if (< amount 4) 4 (min (+ amount 4) 3996))
      (if (> amount 4) (max 4 (- amount 4)) 2)))

(define-local-function amount-within (above below)
  "The amount nearest to ABOVE/BELOW, or NIL for more than *MOST*."
  (let ((amount (floor (+ (* 8 above) below) (* 2 below))))
    (if (<= amount 3996) amount nil)))

(define-local-function short-number (text most)
  "The integer that TEXT writes in up to MOST digits, or NIL."
  (if (<= (length text) most) (whole-number text) nil))

(define-local-function decimal-amount (whole decimals)
  "The amount of WHOLE.DECIMALS, strings either of which may be empty."
  (let ((above (if (equal whole "") 0 (short-number whole 3)))
        (below (short-number decimals 4))
        (scale (nth (length decimals) '(1 10 100 1000 10000))))
    (if (and above below) (amount-within (+ (* above scale) below) scale) nil)))

(define-local-function fraction-amount (whole fraction)
  "The amount of WHOLE, a string, and FRACTION, a list of two."
  (let ((whole (short-number whole 3)) (above (short-number (first fraction) 2))
        (below (short-number (second fraction) 2)))
    (if (and whole above below (plusp below))
        (amount-within (+ (* whole below) above) below)
        nil)))

(define-local-function parse-amount (text)
  "The amount TEXT writes: \"2\", \"1.5\", \"1 1/2\", \"1½\" or \".25\", to the
nearest quarter.  NIL when it writes none, or more than *MOST*."
  (let* ((text (trim text)) (decimal (fields text ".,"))
         (words (remove-if (lambda (word) (equal word "")) (fields text " ")))
         (fraction (fields (or (car (reverse words)) "") "/"))
         (last (if (equal text "") "" (subseq text (1- (length text)))))
         (quarters (position-if (lambda (part) (equal part last)) '("¼" "½" "¾"))))
    (cond ((short-number text 3) (* 4 (whole-number text)))
          (quarters
           (let ((whole (trim (subseq text 0 (1- (length text))))))
             (cond ((equal whole "") (1+ quarters))
                   ((short-number whole 3) (+ (* 4 (whole-number whole)) quarters 1))
                   (t nil))))
          ((= (length decimal) 2) (decimal-amount (first decimal) (second decimal)))
          ((and (= (length fraction) 2) (<= (length words) 2))
           (fraction-amount (if (= (length words) 2) (first words) "0") fraction))
          (t nil))))

(defun read-initials (text)
  "TEXT as initials: two to five letters, in capitals; or NIL."
  (and (stringp text)
       (let ((initials (string-upcase (string-trim " " text))))
         (and (cl-ppcre:scan "\\A[A-Z]{2,5}\\z" initials) initials))))

;;; The day of the trip

(defparameter *day* (* 24 60 60))

(defparameter *between-trips* 14 "How many days there are from a trip to the next.")

(defun time-date (time &optional zone)
  "The day of the universal time TIME, as \"2027-01-09\", in ZONE or else where
this runs."
  (multiple-value-bind (second minute hour day month year)
      (if zone (decode-universal-time time zone) (decode-universal-time time))
    (declare (ignore second minute hour))
    (format nil "~4,'0D-~2,'0D-~2,'0D" year month day)))

(defun date-time (date)
  "The universal time at which DATE, \"2027-01-09\", starts in UTC; NIL when it
is no day of this century."
  (and (stringp date)
       (cl-ppcre:register-groups-bind ((#'parse-integer year month day))
           ("\\A(20[0-9]{2})-(0[1-9]|1[0-2])-(0[1-9]|[12][0-9]|3[01])\\z" date)
         (let ((time (+ (encode-universal-time 0 0 0 1 month year 0) (* (1- day) *day*))))
           ;; The 31st of February is a day of March.
           (and (string= date (time-date time 0)) time)))))

(defun trip-after (date today)
  "The day of the trip after the one of DATE, when that is done, on the day
TODAY: two weeks later, or as many times two as it takes to come after TODAY.
NIL when DATE is."
  (let ((time (date-time date)) (today (date-time today)))
    (and time
         (loop do (incf time (* *between-trips* *day*))
               while (and today (<= time today))
               finally (return (time-date time 0))))))

(defun set-trip (run date)
  "RUN with its trip on the day DATE; NIL for none set."
  (if (and (not (eq (getf run :phase) :closed)) (or (null date) (date-time date)))
      (put run :trip date)
      run))

;;; A new list, and the people

(defun new-run (number now)
  (list :number number :phase :open :opened now :started nil :closed nil :trip nil
        :people '() :asks '() :stock '() :revised '() :lines '()
        :shoppers '() :rows '()))

(defun next-run (run now)
  "The list after RUN: with the same people asking for the same, none of whom
has put their initials to it, and the trip after RUN's."
  (let ((next (new-run (1+ (getf run :number)) now)))
    (put (put (put next :people (loop for (who) in (people run) collect (list who nil)))
              :asks (getf run :asks))
         :trip (trip-after (getf run :trip) (time-date now)))))

(defun people (run) (getf run :people))

(defun person-p (run who) (and (assoc who (people run) :test #'equal) t))

(defun signed-p (run who) (and (second (assoc who (people run) :test #'equal)) t))

(defparameter *max-people* 60)

(defun open-p (run) (eq (getf run :phase) :open))

(defun add-person (run who)
  "RUN with WHO among its people."
  (if (or (person-p run who) (not (open-p run)) (>= (length (people run)) *max-people*))
      run
      (put run :people (sort (append (people run) (list (list who nil)))
                             #'string< :key #'first))))

(defun remove-person (run who)
  "RUN without WHO and what WHO asks for: someone who has moved out."
  (flet ((theirs-p (entry) (equal (second entry) who)))
    (if (open-p run)
        (put (put run :people (remove who (people run) :key #'first :test #'equal))
             :asks (remove-if #'theirs-p (getf run :asks)))
        run)))

(defun set-signed (run who signed)
  (if (and (open-p run) (person-p run who))
      (put run :people (loop for (other was) in (people run)
                             collect (list other (if (equal other who) signed was))))
      run))

(defun sign (run who now)
  "RUN with WHO's initials put to what WHO asks for, which now counts."
  (set-signed run who now))

(defun unsign (run who) (set-signed run who nil))

;;; What they ask for

(defparameter *max-asks-each* 300)

(defun asks-of (run who)
  "What WHO asks for, as (item amount), in the order added."
  (loop for (item initials amount) in (getf run :asks)
        when (equal initials who) collect (list item amount)))

(defun ask (run who item amount)
  "RUN with WHO asking for AMOUNT of ITEM; NIL for none any more."
  (let* ((run (add-person run who))
         (asks (getf run :asks))
         (known (find-if (lambda (ask) (and (equal (first ask) item) (equal (second ask) who)))
                         asks)))
    (cond ((not (and (open-p run) (person-p run who))) run)
          ((null amount) (put run :asks (remove known asks)))
          (known (put run :asks (substitute (list item who amount) known asks)))
          ((>= (length (asks-of run who)) *max-asks-each*) run)
          (t (put run :asks (append asks (list (list item who amount))))))))

(defun askers (run item)
  "Who asks for ITEM, as (initials amount), those alone who have put their
initials to it."
  (loop for (asked who amount) in (getf run :asks)
        when (and (equal asked item) (signed-p run who))
          collect (list who amount)))

(defun asked (run item)
  "How much of ITEM is asked for."
  (reduce #'+ (askers run item) :key #'second))

(defun asked-items (run)
  "The items that someone who has put their initials asks for."
  (remove-duplicates (loop for (item who) in (getf run :asks)
                           when (signed-p run who) collect item)
                     :test #'equal :from-end t))

;;; The final check

(defun with-amount (run key item amount)
  (if (open-p run)
      (let ((others (remove item (getf run key) :key #'first :test #'equal)))
        (put run key (if amount (append others (list (list item amount))) others)))
      run))

(defun set-stock (run item amount)
  "RUN with AMOUNT of ITEM in the kitchen; NIL for not counted."
  (with-amount run :stock item amount))

(defun stock-of (run item) (second (assoc item (getf run :stock) :test #'equal)))

(defun revise (run item amount)
  "RUN with AMOUNT of ITEM to be bought whatever is asked; NIL for what is."
  (with-amount run :revised item amount))

(defun revised-of (run item) (second (assoc item (getf run :revised) :test #'equal)))

;;; How much to buy

(defun to-buy (asked correction stock tolerance pack)
  "How much to buy of what people ask ASKED of, who use CORRECTION times what
they ask, when there is STOCK and it is sold by PACK: whole packs, enough for
that, and nearest to TOLERANCE percent more.

The tolerance is rounded to the nearest pack where the need is rounded up, as
a tenth more than one jar would otherwise be two."
  (let ((need (max 0 (- (* asked correction) stock))))
    (* pack (max (ceiling need pack)
                 (floor (+ (/ (* need (+ 100 tolerance)) 100 pack) 1/2))))))

(defun line-of (run item)
  (find item (getf run :lines) :key (lambda (line) (getf line :item)) :test #'equal))

(defun row-in (rows item)
  (find item rows :key (lambda (row) (getf row :item)) :test #'equal))

(defun bought (run item)
  "How much of ITEM was got on RUN's trip."
  (or (getf (row-in (getf run :rows) item) :got) 0))

(defparameter *lists-measured* 3 "How many lists the correction looks back on.")

(defun correction (item stock runs)
  "How much of ITEM the household uses for each that it asks, when there is
STOCK of it now (NIL for not counted): what was in the kitchen, and was bought,
and is there no more, by what was asked, over the last lists on which both were
counted.  RUNS are the closed lists, the last first.  1 until it is measured,
and never less than a half nor more than two: one odd count is not to empty the
kitchen or fill it."
  (let ((used 0) (wanted 0) (measured 0) (after stock))
    (dolist (run runs)
      (let* ((line (line-of run item))
             (asked (if line (getf line :asked) 0))
             (before (stock-of run item)))
        (when (and after before (plusp asked))
          (incf used (max 0 (- (+ before (bought run item)) after)))
          (incf wanted asked)
          (incf measured))
        (setf after before))
      (when (= measured *lists-measured*) (return)))
    (if (zerop measured)
        1
        (max 1/2 (min 2 (/ used wanted))))))

(defun plan-line (run item runs)
  "What is to be bought of ITEM, a plist of BHW/GROCERY/CATALOGUE's, and why:
its :ITEM id, :NAME, :UNIT, :SECTION and :SHOP; how much is :ASKED, by :WHO; the
:STOCK; the correction, in :PERCENT; what that makes, :SUGGESTED; the
check's :REVISED; and what is to :BUY."
  (let* ((id (getf item :id))
         (stock (stock-of run id))
         (asked (asked run id))
         (correction (correction id stock runs))
         (suggested (min *most* (to-buy asked correction (or stock 0)
                                        (getf item :tolerance) (getf item :pack))))
         (revised (revised-of run id)))
    (list :item id :name (getf item :name) :unit (catalogue:size-of item)
          :section (getf item :section) :shop (getf item :shop)
          :asked asked :who (askers run id) :stock stock
          :percent (round (* 100 correction)) :tolerance (getf item :tolerance)
          :suggested suggested :revised revised :buy (or revised suggested))))

(defun plan-lines (run find-item runs)
  "A PLAN-LINE for each item asked for, or that the check wants: FIND-ITEM
gives the item of an id."
  (loop for id in (remove-duplicates (append (asked-items run)
                                             (mapcar #'first (getf run :revised)))
                                     :test #'equal :from-end t)
        for item = (funcall find-item id)
        when item collect (plan-line run item runs)))

;;; The trip

(defun new-row (line)
  (list :item (getf line :item) :shop (getf line :shop) :got nil :by nil :at 0
        :for nil :dealt 0 :aisle nil :aisle-shop nil :noted 0))

(defun start-shopping (run lines now)
  "RUN with LINES to be bought.  What was ticked before RUN went back to being
open stays so."
  (if (open-p run)
      (put (put (put (put run :phase :shopping) :started now) :lines lines)
           :rows (loop for line in lines
                       when (plusp (getf line :buy))
                         collect (or (row-in (getf run :rows) (getf line :item))
                                     (new-row line))))
      run))

(defun back-to-open (run)
  (if (eq (getf run :phase) :shopping) (put run :phase :open) run))

(defun close-run (run now)
  (if (eq (getf run :phase) :shopping)
      (put (put run :phase :closed) :closed now)
      run))

(defun add-late (run item amount who)
  "RUN, being shopped, with AMOUNT of ITEM to buy as well, which WHO thought of
now."
  (if (and (eq (getf run :phase) :shopping) (not (row-in (getf run :rows) (getf item :id))))
      (let ((line (list :item (getf item :id) :name (getf item :name)
                        :unit (catalogue:size-of item) :section (getf item :section)
                        :shop (getf item :shop) :asked amount :who (list (list who amount))
                        :stock nil :percent 100 :tolerance 0
                        :suggested amount :revised nil :buy amount)))
        (put (put run :lines (append (remove (getf item :id) (getf run :lines)
                                             :key (lambda (line) (getf line :item))
                                             :test #'equal)
                                     (list line)))
             :rows (append (getf run :rows) (list (new-row line)))))
      run))

(defun waiting (run)
  "Those of RUN's people who have not put their initials to what they ask for."
  (loop for (who signed) in (people run) unless signed collect who))

(defun stage (run)
  "How far RUN is: :ASKING while initials are awaited, :CHECKING once everybody
has put theirs, :FINAL when what to buy is settled, and :SHOPPING from the first
shopper, or the first item got, on."
  (cond ((and (open-p run) (or (null (people run)) (waiting run))) :asking)
        ((open-p run) :checking)
        ((or (getf run :shoppers) (find-if (lambda (row) (getf row :got)) (getf run :rows)))
         :shopping)
        (t :final)))

;;; The shopping: what the browser changes too

(defun shopping (run)
  "What the shoppers' phones have of RUN."
  (list :run (getf run :number) :shoppers (getf run :shoppers)
        :rows (and (not (open-p run)) (getf run :rows))))

(defun with-shopping (run shopping)
  "RUN with SHOPPING's rows and shoppers."
  (if (open-p run)
      run
      (put (put run :rows (getf shopping :rows)) :shoppers (getf shopping :shoppers))))

(define-local-function row-of (state item)
  "The row of ITEM in STATE, or NIL."
  (find-if (lambda (row) (equal (getf row :item) item)) (getf state :rows)))

(define-local-function with-row (state row)
  "STATE with ROW in place of the one of its item."
  (put state :rows (mapcar (lambda (other)
                             (if (equal (getf other :item) (getf row :item)) row other))
                           (getf state :rows))))

(define-local-function later-than (time now)
  "NOW, or just after TIME if that is not before it: of two changes to a row
the last is the later, also within a second."
  (max now (1+ time)))

(define-local-function tick (state item amount who now)
  "STATE with AMOUNT of ITEM got by WHO; NIL for not got after all."
  (let ((row (row-of state item)))
    (if row
        (with-row state (put (put (put row :got amount) :by who)
                             :at (later-than (getf row :at) now)))
        state)))

(define-local-function move-row (state item shop who now)
  "STATE with ITEM, not got, to be looked for in SHOP, or \"none\"."
  (let ((row (row-of state item)))
    (if row
        (with-row state (put (put (put (put row :shop shop) :got nil) :by who)
                             :at (later-than (getf row :at) now)))
        state)))

(define-local-function hand-row (state item who now)
  "STATE with ITEM falling to WHO."
  (let ((row (row-of state item)))
    (if row
        (with-row state (put (put row :for who) :dealt (later-than (getf row :dealt) now)))
        state)))

(define-local-function note-aisle (state item shop aisle now)
  "STATE with ITEM found to stand at AISLE of SHOP."
  (let ((row (row-of state item)))
    (if row
        (with-row state (put (put (put row :aisle aisle) :aisle-shop shop)
                             :noted (later-than (getf row :noted) now)))
        state)))

(define-local-function last-by (rows who last)
  "The one of LAST, a row or NIL, and ROWS that WHO got last."
  (if rows
      (let ((row (car rows)))
        (last-by (cdr rows) who
                 (if (and (getf row :got) (equal (getf row :by) who)
                          (or (null last) (> (getf row :at) (getf last :at))))
                     row
                     last)))
      last))

(defparameter *max-shoppers* 6)

(defun add-shopper (state who)
  (let ((shoppers (getf state :shoppers)))
    (if (or (member who shoppers :test #'equal) (>= (length shoppers) *max-shoppers*))
        state
        (put state :shoppers (append shoppers (list who))))))

(defun remove-shopper (state who)
  (put state :shoppers (remove who (getf state :shoppers) :test #'equal)))

(defun share-out (state orders now)
  "STATE with what is not got yet shared out among its shoppers: in each shop
an unbroken part of the way through it to each, as many items to one as to the
other.  ORDERS is a list of (shop items), the items in the order one comes by
them.  Whoever ticked last furthest along gets the part furthest along."
  (let* ((places (loop for (nil items) in orders
                       append (loop for item in items for place from 0
                                    collect (cons item place))))
         (shoppers (stable-sort (copy-list (getf state :shoppers)) #'<
                                :key (lambda (who)
                                       (let ((last (last-by (getf state :rows) who nil)))
                                         (or (cdr (assoc (getf last :item) places :test #'equal))
                                             -1)))))
         (count (length shoppers)))
    (when shoppers
      (loop for (shop items) in orders
            for left = (loop for item in items
                             for row = (row-of state item)
                             when (and row (null (getf row :got)) (equal (getf row :shop) shop))
                               collect item)
            do (loop for item in left
                     for place from 0
                     for who = (nth (floor (* place count) (length left)) shoppers)
                     unless (equal who (getf (row-of state item) :for))
                       do (setf state (hand-row state item who now)))))
    state))

;;; Phones that come back

(defparameter *registers*
  '((:at :shop :got :by) (:dealt :for) (:noted :aisle :aisle-shop))
  "What of a row changes together, after the time it did.")

(defun later-part (row other register)
  "Which of ROW and OTHER has REGISTER as it was changed last.  Two changes of
one second are told apart by what they say, so that the answer does not hang on
which is asked about first."
  (flet ((key (row) (mapcar (lambda (key) (getf row key)) register)))
    (let ((time (getf row (first register))) (other-time (getf other (first register))))
      (cond ((> time other-time) row)
            ((< time other-time) other)
            ((string< (value-text (key row)) (value-text (key other))) other)
            (t row)))))

(defun merge-rows (row other)
  (loop with merged = row
        for register in *registers*
        for from = (later-part row other register)
        do (dolist (key register)
             (setf merged (put merged key (getf from key))))
        finally (return merged)))

(defun merge-shopping (state other)
  "STATE, with what was changed later in OTHER, of the same list, taken from
there.  The items and the shoppers are STATE's."
  (put state :rows (loop for row in (getf state :rows)
                         for theirs = (row-in (getf other :rows) (getf row :item))
                         collect (if theirs (merge-rows row theirs) row))))

(defun read-shopping (value now)
  "The shopping that VALUE writes, which a page sent (CLOG-LOCAL:READ-VALUE), or
NIL when it writes none.  Anyone can send anything: a row that is not as it
should be is left out, and nothing is later than NOW."
  (labels ((time-of (row key)
             (let ((time (field row key)))
               (if (and (integerp time) (plusp time)) (min time now) 0)))
           (shop-p (shop) (assoc shop catalogue:*shops* :test #'equal))
           (who (row key) (let ((who (field row key)))
                            (and who (read-initials who)))))
    (let ((number (field value :run)) (rows (field value :rows)))
      (when (and (integerp number) (listp rows))
        (list :run number :shoppers '()
              :rows (loop for row in rows
                          repeat 2000
                          for shop = (field row :shop)
                          for got = (field row :got)
                          for aisle = (field row :aisle)
                          when (and (stringp (field row :item))
                                    (or (equal shop "none") (shop-p shop))
                                    (or (null got) (and (integerp got) (<= 0 got *most*)))
                                    (or (null aisle)
                                        (and (stringp aisle) (<= 1 (length aisle) 24)
                                             (string= aisle (clog-local:trim aisle))
                                             (shop-p (field row :aisle-shop)))))
                            collect (list :item (field row :item) :shop shop :got got
                                          :by (who row :by) :at (time-of row :at)
                                          :for (who row :for) :dealt (time-of row :dealt)
                                          :aisle aisle
                                          :aisle-shop (and aisle (field row :aisle-shop))
                                          :noted (time-of row :noted))))))))
