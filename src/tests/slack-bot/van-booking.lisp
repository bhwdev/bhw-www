;;;; SPDX-FileCopyrightText: 2021  Ben H. W.<foss@bhw.name>
;;;; SPDX-License-Identifier: AGPL-3.0-or-later

(uiop:define-package #:bhw/tests/slack-bot/van-booking
  (:use #:common-lisp)
  (:import-from #:cl-falsify #:defsuite #:deffixture #:deftest #:defexperiment #:expect #:expect-equal
                #:expect-signals)
  (:local-nicknames (#:vb #:bhw/slack-bot/van-booking)
                    (#:bn #:bhw/slack-bot/booking-nlp))
  (:import-from #:bhw/slack-bot/van-booking
                #:make-trip
                #:trip-block-start-row #:trip-day #:trip-vehicle #:trip-destination
                #:trip-departure #:trip-return-time
                #:trip-dep-passengers #:trip-ret-passengers
                #:trip-dep-col #:trip-ret-col #:trip-sheet-name
                #:remind-driver #:view-schedule)
  (:import-from #:bhw/tests/test-utils #:with-mocked-functions)
  (:import-from #:local-time)
  (:import-from #:com.inuoe.jzon)
  (:import-from #:bhw/http #:http-request)
  (:documentation
   "Tests for bhw/slack-bot/van-booking: sheet parsing, trip
lookup, booking writes (with the Google Sheets calls mocked), the
BOOK-NATURAL front end, reminders and the schedule view.  Natural-language
parsing itself is covered in booking-nlp-tests."))

(in-package #:bhw/tests/slack-bot/van-booking)

;; The sheets of these tests are of 2026, and neither their tabs' names nor
;; their days' labels say so: each test runs at noon on Wednesday April 8 2026,
;; but for what binds BN:*NOW* itself.
(deffixture april-2026 (run)
  (let ((bn:*now* (local-time:encode-timestamp 0 0 0 12 8 4 2026)))
    (funcall run)))

(defsuite van-booking :fixtures (april-2026))

;;; --- Helper: build fake spreadsheet rows ---

(defun make-block (day vehicle-dests vehicle-times vehicle-passengers)
  "Build a single time-block's rows (header + dest + dep/ret + times + passengers).
   VEHICLE-DESTS: plist (:dgh \"SHMS\" :lgh \"Shrine\" ...)
   VEHICLE-TIMES: plist (:dgh (\"8:35 am\" \"10:30 am\") ...)
   VEHICLE-PASSENGERS: plist (:dgh ((\"MM\" \"DM\") (\"MM\")) ...) = (dep-list ret-list)"
  (let ((header (list day "" "Chevy" "" "" "DGH" "" "" "LGH" "" "" "Personal" ""))
        (dest-row (list "" "" "" "" "" "" "" "" "" "" "" "" ""))
        (dep-ret (list "" "" "Dep." "Ret." "" "Dep." "Ret." "" "Dep." "Ret." "" "Dep." "Ret."))
        (time-row (list "" "" "" "" "" "" "" "" "" "" "" "" "")))
    ;; Fill destinations
    (loop for (veh dest) on vehicle-dests by #'cddr
          for spec = (assoc veh vb::*vehicles*)
          when spec do (setf (nth (second spec) dest-row) dest))
    ;; Fill times
    (loop for (veh times) on vehicle-times by #'cddr
          for spec = (assoc veh vb::*vehicles*)
          when spec do (setf (nth (second spec) time-row) (first times))
                       (setf (nth (third spec) time-row) (second times)))
    ;; Build passenger rows (up to 10 slots)
    (let ((pass-rows '()))
      (dotimes (r 10)
        (let ((row (make-list 13 :initial-element "")))
          (loop for (veh pax) on vehicle-passengers by #'cddr
                for spec = (assoc veh vb::*vehicles*)
                when spec
                  do (destructuring-bind (dep-pax ret-pax) pax
                       (when (< r (length dep-pax))
                         (setf (nth (second spec) row) (nth r dep-pax)))
                       (when (< r (length ret-pax))
                         (setf (nth (third spec) row) (nth r ret-pax)))))
          (push row pass-rows)))
      (append (list header dest-row dep-ret time-row) (nreverse pass-rows)))))

(defun make-test-sheet (&rest blocks)
  "Build a fake spreadsheet from BLOCKS. Adds 2 header rows before the blocks."
  (let ((title-row (list "" "" "TEST SHEET" "" "" "" "" "" "" "" "" "" ""))
        (steward-row (list "" "" "Stewards: test" "" "" "" "" "" "" "" "" "" "")))
    (append (list title-row steward-row)
            (apply #'append blocks))))

(defparameter *sample-weeks*
  '("Mar 30-Apr 5 (Holy wk)" "Apr 6-12" "Apr 13-19 " "Apr 20-26" "Apr 27-May 3")
  "A fixed week-sheet list bound to VB::*WEEKS* by tests that look sheets up
by date, so they neither depend on the live spreadsheet's tabs nor fetch them.")

;;; --- Unit tests: utility functions ---

(deftest utilities (:suite van-booking)
  ;; col-letter
  (expect (string= "A" (vb::col-letter 0)))
  (expect (string= "C" (vb::col-letter 2)))
  (expect (string= "F" (vb::col-letter 5)))
  (expect (string= "M" (vb::col-letter 12)))

  ;; non-blank-p
  (expect (vb::non-blank-p "hello"))
  (expect (vb::non-blank-p " x "))
  (expect (not (vb::non-blank-p "")))
  (expect (not (vb::non-blank-p "   ")))
  (expect (not (vb::non-blank-p nil)))

  ;; safe-nth
  (expect (string= "b" (vb::safe-nth 1 '("a" "b" "c"))))
  (expect (string= "" (vb::safe-nth 5 '("a" "b"))))
  (expect (string= "" (vb::safe-nth 0 nil)))

  ;; header-cell-p
  (expect (vb::header-cell-p "Chevy"))
  (expect (vb::header-cell-p "chevy"))
  (expect (vb::header-cell-p "Dep."))
  (expect (vb::header-cell-p "MONDAY"))
  (expect (vb::header-cell-p "Sunday"))
  (expect (not (vb::header-cell-p "MM")))
  (expect (not (vb::header-cell-p "BW")))
  (expect (not (vb::header-cell-p "")))

  ;; vehicle-cols
  (multiple-value-bind (dep ret) (vb::vehicle-cols :dgh)
    (expect (= 5 dep))
    (expect (= 6 ret)))
  (multiple-value-bind (dep ret) (vb::vehicle-cols :chevy)
    (expect (= 2 dep))
    (expect (= 3 ret)))
  (expect-signals error (vb::vehicle-cols :nonexistent))

  ;; extract-day-from-header
  (expect (string= "Monday March 30"
                   (vb::extract-day-from-header
                    '("Monday March 30           Monday March 30" "" "Chevy"))))
  (expect (not (vb::extract-day-from-header '("" "" "Chevy"))))
  (expect (string= "Tuesday April 7"
                   (vb::extract-day-from-header '("Tuesday April 7" "" "Chevy"))))
  ;; a double space inside the label (the Nov 16-22 tab's Monday)
  (expect (string= "Monday November 16"
                   (vb::extract-day-from-header
                    '("Monday November  16             Monday November  16" "" "Chevy"))))
  ;; a cell of another shape is still cut at its first double space
  (expect (string= "Week of the 16th"
                   (vb::extract-day-from-header
                    '("Week of the 16th   Week of the 16th" "" "Chevy")))))

;;; --- Unit tests: collect-passengers ---

(deftest collect-passengers (:suite van-booking)
  ;; basic-collection
  (let ((rows '(("" "" "" "" "" "MM" "MM")
                ("" "" "" "" "" "DM" "")
                ("" "" "" "" "" "CG" "")
                ("" "" "" "" "" "" ""))))
    (expect (equal '("MM" "DM" "CG") (vb::collect-passengers rows 0 5 10)))
    (expect (equal '("MM") (vb::collect-passengers rows 0 6 10))))

  ;; stops-at-header
  (let ((rows '(("" "" "" "" "" "MM" "")
                ("" "" "" "" "" "BW" "")
                ("" "" "" "" "" "Chevy" "")
                ("" "" "" "" "" "XX" ""))))
    (expect (equal '("MM" "BW") (vb::collect-passengers rows 0 5 10))))

  ;; stops-at-dep
  (let ((rows '(("" "" "" "" "" "MM" "")
                ("" "" "" "" "" "Dep." ""))))
    (expect (equal '("MM") (vb::collect-passengers rows 0 5 10))))

  ;; respects-max-rows
  (let ((rows '(("" "" "" "" "" "A" "")
                ("" "" "" "" "" "B" "")
                ("" "" "" "" "" "C" ""))))
    (expect (equal '("A" "B") (vb::collect-passengers rows 0 5 2))))

  ;; empty-column
  (let ((rows '(("" "" "" "" "" "" ""))))
    (expect (equal '() (vb::collect-passengers rows 0 5 10))))

  ;; passes over a cleared cell
  ;; Clearing DM's cell left a gap; CG, under it, is still on the trip.
  (let ((rows '(("" "" "" "" "" "MM" "")
                ("" "" "" "" "" "" "")
                ("" "" "" "" "" "CG" "")
                ("" "" "" "" "" "" ""))))
    (expect (equal '(("MM" "CG") (0 2) (1 3))
                   (multiple-value-list (vb::collect-passengers rows 0 5 10)))))

  ;; a note is neither a passenger nor room for one
  (let ((rows '(("" "" "" "" "" "" "")
                ("" "" "" "" "" "unavailable " "")
                ("" "" "" "" "" "BW" "")
                ("" "" "" "" "" "C&S" "")
                ("" "" "" "" "" "?" ""))))
    (expect (equal '(("BW" "C&S" "?") (2 3 4) (0))
                   (multiple-value-list (vb::collect-passengers rows 0 5 10)))))

  ;; stops at the next block's header row
  ;; A return column is blank on a header row (its label is over the
  ;; departure column), so the row is known by \"Chevy\" in column C.
  (let ((rows '(("" "" "" "" "" "" "MM")
                ("" "" "" "" "" "" "")
                ("" "" "Chevy" "" "" "DGH" "")
                ("" "" "" "" "" "" "XX"))))
    (expect (equal '("MM") (vb::collect-passengers rows 0 6 10)))))

;;; --- Unit tests: parse-schedule ---

(deftest parse-schedule (:suite van-booking)
  ;; single-block
  (let* ((block (make-block "Monday April 20           Monday April 20"
                            '(:dgh "SHMS" :lgh "Shrine")
                            '(:dgh ("8:35 am" "10:30 am") :lgh ("5:00 pm" "8:00 pm"))
                            '(:dgh (("MM" "DM") ("MM")) :lgh (("MK") ("MK")))))
         (sheet (make-test-sheet block))
         (trips (vb::parse-schedule sheet :sheet-name "test-sheet")))
    ;; 4 vehicles * 1 block = 4 trips
    (expect (= 4 (length trips)))
    ;; Check DGH trip
    (let ((dgh (find :dgh trips :key #'trip-vehicle)))
      (expect dgh)
      (expect (string= "Monday April 20" (trip-day dgh)))
      (expect (string= "SHMS" (trip-destination dgh)))
      (expect (string= "8:35 am" (trip-departure dgh)))
      (expect (string= "10:30 am" (trip-return-time dgh)))
      (expect (equal '("MM" "DM") (trip-dep-passengers dgh)))
      (expect (equal '("MM") (trip-ret-passengers dgh)))
      (expect (= 3 (trip-block-start-row dgh)))
      (expect (string= "test-sheet" (trip-sheet-name dgh))))
    ;; Check LGH trip
    (let ((lgh (find :lgh trips :key #'trip-vehicle)))
      (expect (string= "Shrine" (trip-destination lgh)))
      (expect (equal '("MK") (trip-dep-passengers lgh)))))

  ;; multiple-blocks
  (let* ((b1 (make-block "Monday April 20           Monday April 20"
                         '(:dgh "SHMS") '(:dgh ("8 am" "10 am")) '(:dgh (("MM") ("MM")))))
         (b2 (make-block ""  ; no day header = same day
                         '(:lgh "Shrine") '(:lgh ("5 pm" "8 pm")) '(:lgh (("MK") ("MK")))))
         (sheet (make-test-sheet b1 (block-spacer) b2))
         (trips (vb::parse-schedule sheet)))
    ;; 4 vehicles * 2 blocks = 8 trips
    (expect (= 8 (length trips)))
    ;; First block at row 3, second at row 18
    (let ((block1-trips (remove-if-not (lambda (tr) (= 3 (trip-block-start-row tr))) trips))
          (block2-trips (remove-if-not (lambda (tr) (= 18 (trip-block-start-row tr))) trips)))
      (expect (= 4 (length block1-trips)))
      (expect (= 4 (length block2-trips)))))

  ;; block-rows-follow-the-sheet
  ;; A block's start row is the row its header is on, not its ordinal
  ;; times fifteen.  Two rows inserted by hand under the first block (the
  ;; "Oct 5-11" tab had that under Sunday's first block) put the second
  ;; block on row 20, and that is where a booking for it must be written.
  (let* ((b1 (make-block "Sunday October 11           Sunday October 11"
                         '(:dgh "St. Paul") '(:dgh ("11:00 am" "2:30 pm")) '(:dgh (("GL") ("GL")))))
         (b2 (make-block "" '() '() '()))
         (sheet (make-test-sheet b1 (block-spacer) (block-spacer) (block-spacer) b2)))
    (expect (equal '(3 20)
                   (remove-duplicates (mapcar #'trip-block-start-row (vb::parse-schedule sheet)))))
    )

  ;; day-carries-forward
  (let* ((b1 (make-block "Tuesday April 7           Tuesday April 7"
                         '() '() '()))
         (b2 (make-block "" '() '() '()))
         (sheet (make-test-sheet b1 b2))
         (trips (vb::parse-schedule sheet)))
    ;; Both blocks should have "Tuesday April 7"
    (expect (= 8 (length trips)))
    (dolist (tr trips)
      (expect (string= "Tuesday April 7" (trip-day tr)))))

  ;; no-dest-row
  ;; When dest row is missing (gviz drops it), parser should handle gracefully
  ;; Simulate: header row followed directly by Dep./Ret.
  (let* ((rows (list (list "" "" "TEST SHEET" "" "" "" "" "" "" "" "" "" "")
                     (list "" "" "Stewards" "" "" "" "" "" "" "" "" "" "")
                     (list "Wednesday April 8" "" "Chevy" "" "" "DGH" "" "" "LGH" "" "" "Personal" "")
                     (list "" "" "Dep." "Ret." "" "Dep." "Ret." "" "Dep." "Ret." "" "Dep." "Ret.")
                     (list "" "" "" "" "" "8:35 am" "10:30 am" "" "" "" "" "" "")
                     (list "" "" "" "" "" "MM" "MM" "" "" "" "" "" "")))
         (trips (vb::parse-schedule rows)))
    (let ((dgh (find :dgh trips :key #'trip-vehicle)))
      (expect dgh)
      (expect (string= "" (trip-destination dgh)))
      (expect (string= "8:35 am" (trip-departure dgh)))
      (expect (equal '("MM") (trip-dep-passengers dgh)))))

  ;; weekday-label-row
  ;; The sheet keeps a weekday reminder in the Personal column (L) on the
  ;; last row of each block.  gviz drops empty rows, so for a block with
  ;; no destination and no times that reminder is the row found at the
  ;; time offset.  It must not be read as a Personal departure time
  ;; (which made /view list a PERSONAL trip departing at "Saturday" for
  ;; every unbooked block and marked the Personal slot as taken).
  (let* ((rows (list (list "" "" "TEST SHEET" "" "" "" "" "" "" "" "" "" "")
                     (list "" "" "Stewards" "" "" "" "" "" "" "" "" "" "")
                     (list "Saturday September 5" "" "Chevy" "" "" "DGH" "" "" "LGH" "" "" "Personal" "")
                     (list "" "" "Dep." "Ret." "" "Dep." "Ret." "" "Dep." "Ret." "" "Dep." "Ret.")
                     (list "" "" "" "" "" "" "" "" "" "" "" "Saturday" "")
                     (list "" "" "Chevy" "" "" "DGH" "" "" "LGH" "" "" "Personal" "")
                     (list "" "" "Dep." "Ret." "" "Dep." "Ret." "" "Dep." "Ret." "" "Dep." "Ret.")
                     (list "" "" "" "" "" "" "" "" "" "" "" "Saturday" "")))
         (trips (vb::parse-schedule rows)))
    (expect (= 8 (length trips)))
    (dolist (tr trips)
      (expect (string= "Saturday September 5" (trip-day tr)))
      (expect (string= "" (trip-destination tr)))
      (expect (string= "" (trip-departure tr)))
      (expect (string= "" (trip-return-time tr)))
      (expect (not (trip-dep-passengers tr)))
      (expect (not (vb::booked-trip-p tr))))
    ;; ... so the Personal slot is free for a new booking
    (expect (vb::find-empty-slot trips 20260905 :personal)))

  ;; label-row-p
  (expect (vb::label-row-p '("" "" "" "" "" "" "" "" "" "" "" "Saturday" "")))
  (expect (vb::label-row-p '("" "" "" "" "" "" "" "" "" "" "" "MONDAY" "")))
  (expect (vb::label-row-p '("Saturday September 5" "" "Chevy" "" "" "DGH" "" "" "LGH" "" "" "Personal" "")))
  (expect (vb::label-row-p '("" "" "Dep." "Ret." "" "Dep." "Ret." "" "Dep." "Ret." "" "Dep." "Ret.")))
  (expect (vb::label-row-p '("" "")))
  (expect (not (vb::label-row-p '("" "" "" "" "" "8:35 am" "10:30 am" "" "" "" "" "" ""))))
  (expect (not (vb::label-row-p '("" "" "SHMS" "" "" "" "" "" "" "" "" "" ""))))
  (expect (not (vb::label-row-p '("" "" "" "" "" "MM" "" "" "" "" "" "Saturday" "")))))

;;; --- Unit tests: find-trips ---

(defun sample-trips ()
  "Four trips over three days for the FIND-TRIPS tests."
  (list (make-trip :day "Monday April 20" :date 20260420 :vehicle :dgh
                   :destination "SHMS" :departure "8 am")
        (make-trip :day "Monday April 20" :date 20260420 :vehicle :lgh
                   :destination "Shrine" :departure "5 pm")
        (make-trip :day "Tuesday April 21" :date 20260421 :vehicle :dgh
                   :destination "SHMS" :departure "10 am")
        (make-trip :day "Wednesday April 22" :date 20260422 :vehicle :chevy
                   :destination "" :departure "")))

(deftest find-trips (:suite van-booking)
  (flet ((found (trips &rest filters)
           (length (apply #'vb::find-trips trips filters))))
    (let ((trips (sample-trips)))
      ;; by date
      (expect (= 2 (found trips :date 20260420)))
      (expect (= 1 (found trips :date 20260421)))
      (expect (= 0 (found trips :date 20260423)))
      ;; by destination, a part of it, in any case
      (expect (= 2 (found trips :destination "SHMS")))
      (expect (= 2 (found trips :destination "shms")))
      (expect (= 1 (found trips :destination "Shr")))
      ;; by both
      (expect (= 1 (found trips :date 20260420 :destination "SHMS")))
      (expect (= 0 (found trips :date 20260421 :destination "Shrine")))
      ;; by neither, and by a blank destination
      (expect (= 4 (found trips)))
      (expect (= 0 (found trips :destination ""))))
    ;; the same day of another year is another day
    (expect (= 0 (found (sample-trips) :date 20270420)))
    ;; a trip without a date is on no day, and no date finds no trip
    (let ((undated (list (make-trip :day "Monday"))))
      (expect (= 0 (found undated :date 20260420)))
      (expect (= 0 (found undated :date nil)))
      (expect (= 0 (found (sample-trips) :date nil))))))

;;; --- Unit tests: find-empty-slot ---

;;; --- Unit tests: filter-new-passengers ---

(deftest filter-new-passengers (:suite van-booking)
  ;; removes-existing
  (expect (equal '("CG") (vb::filter-new-passengers '("MM" "DM" "CG") '("MM" "DM"))))

  ;; case-insensitive
  (expect (equal '() (vb::filter-new-passengers '("mm") '("MM"))))

  ;; all-new
  (expect (equal '("A" "B") (vb::filter-new-passengers '("A" "B") '())))

  ;; all-existing
  (expect (equal '() (vb::filter-new-passengers '("X" "Y") '("X" "Y"))))

  ;; empty-input
  (expect (equal '() (vb::filter-new-passengers '() '("X")))))

(defun slot-trips ()
  "One Monday with the DGH taken and the other vehicles free."
  (list (make-trip :day "Monday April 20" :date 20260420 :vehicle :dgh
                   :destination "SHMS" :departure "8 am")
        (make-trip :day "Monday April 20" :date 20260420 :vehicle :lgh
                   :destination "" :departure "")
        (make-trip :day "Monday April 20" :date 20260420 :vehicle :chevy
                   :destination "" :departure "")
        (make-trip :day "Monday April 20" :date 20260420 :vehicle :personal
                   :destination "" :departure "")))

(deftest find-empty-slot (:suite van-booking)
  ;; auto-priority
  ;; DGH is taken, should pick LGH (next in priority)
  (let ((slot (vb::find-empty-slot (slot-trips) 20260420)))
    (expect slot)
    (expect (eq :lgh (trip-vehicle slot))))

  ;; preferred-vehicle
  (let ((slot (vb::find-empty-slot (slot-trips) 20260420 :chevy)))
    (expect slot)
    (expect (eq :chevy (trip-vehicle slot))))

  ;; preferred-taken
  ;; DGH is taken
  (expect (not (vb::find-empty-slot (slot-trips) 20260420 :dgh)))

  ;; personal-not-auto
  ;; Personal should not be auto-selected even though it's empty
  (let ((all-taken (list (make-trip :date 20260420 :vehicle :dgh
                                    :destination "X" :departure "8")
                         (make-trip :date 20260420 :vehicle :lgh
                                    :destination "Y" :departure "9")
                         (make-trip :date 20260420 :vehicle :chevy
                                    :destination "Z" :departure "10")
                         (make-trip :date 20260420 :vehicle :personal
                                    :destination "" :departure ""))))
    (expect (not (vb::find-empty-slot all-taken 20260420)))
    ;; ... unless asked for explicitly
    (expect (eq :personal (trip-vehicle (vb::find-empty-slot all-taken 20260420 :personal)))))

  ;; wrong-day
  (expect (not (vb::find-empty-slot (slot-trips) 20260421))))

(deftest passengers-under-a-cleared-cell (:suite van-booking)
  ;; Taking someone off a trip by clearing their cell left a gap, and the
  ;; parse stopped there: those written under it were off the trip, so the
  ;; scheduler reminded none of them.
  (let* ((block (make-block "Monday April 20           Monday April 20"
                            '(:dgh "SHMS" :lgh "Shrine")
                            '(:dgh ("8:35 am" "10:30 am") :lgh ("5:00 pm" "8:00 pm"))
                            '(:dgh (("BW" "" "JC" "" "DM") ("BW" "" "" "JC"))
                              :lgh (("" "unavailable") ()))))
         ;; What the live tab has under its last block, in the Chevy columns.
         (footer '(("" "" "" "" "" "" "" "" "" "" "" "" "")
                   ("" "" "SECTION RESERVED FOR FORMULAS" "" "" "" "" "" "" "" "" "" "")
                   ("" "" "Weekday" "Month" "Day" "" "" "" "" "" "" "" "")
                   ("" "" "Monday" "April" "20" "" "" "" "" "" "" "" "")))
         (trips (vb::parse-schedule (append (make-test-sheet block) footer)
                                    :sheet-name "Apr 20-26"))
         (dgh (find :dgh trips :key #'trip-vehicle))
         (lgh (find :lgh trips :key #'trip-vehicle))
         (chevy (find :chevy trips :key #'trip-vehicle)))
    ;; everyone under a gap is read, at the row they are on
    (expect (equal '("BW" "JC" "DM") (trip-dep-passengers dgh)))
    (expect (equal '(4 6 8) (vb::trip-dep-passenger-rows dgh)))
    (expect (equal '(5 7 9 10 11 12 13) (vb::trip-dep-open-rows dgh)))
    (expect (equal '("BW" "JC") (trip-ret-passengers dgh)))
    (expect (equal '(4 7) (vb::trip-ret-passenger-rows dgh)))
    ;; a note under a gap is nobody, and nobody drives
    (expect (equal '() (trip-dep-passengers lgh)))
    ;; the rows under a tab's last block are no passengers
    (expect (equal '() (trip-dep-passengers chevy)))
    (expect (equal '() (trip-ret-passengers chevy)))
    ;; the scheduler's lookups find them
    (expect (equal (list dgh) (vb::trips-for-passenger-today "DM" trips)))
    (expect (equal (list dgh) (vb::trips-for-return-passenger-today "JC" trips)))
    (expect (string= "BW is the driver of the DGH for a trip to SHMS departing at 8:35 am and JC, DM are passengers."
                     (vb::remind-departure dgh)))))

;;; --- Unit tests: print-trip ---

;;; --- Unit tests: add-passengers deduplication ---

(defun parsed-trip (vehicle dep ret &key (destination "SHMS"))
  "The VEHICLE trip to DESTINATION of a one-block fixture sheet (tab \"test\",
block header on row 3, \"Monday April 20\") whose VEHICLE columns hold DEP and RET,
lists of cells from the first passenger row down (\"\" for a cleared one),
as PARSE-SCHEDULE reads it: WRITE-PASSENGERS writes to the rows it found."
  (find vehicle
        (vb::parse-schedule
         (make-test-sheet (make-block "Monday April 20" (list vehicle destination) '()
                                      (list vehicle (list dep ret))))
         :sheet-name "test")
        :key #'trip-vehicle))

(defun recorded-writes (thunk)
  "The (RANGE VALUES) of every VB::WRITE-RANGE THUNK makes, in order, none
of them made."
  (let ((writes '()))
    (with-mocked-functions ((vb::write-range
                             (lambda (range values &key sheet-name)
                               (declare (ignore sheet-name))
                               (push (list range values) writes))))
      (let ((*standard-output* (make-broadcast-stream)))
        (funcall thunk)))
    (reverse writes)))


(deftest add-passengers-dedup (:suite van-booking)
    ;; The writer itself, called directly: ADD-PASSENGERS re-reads the sheet
    ;; and refuses conflicts before delegating here, and that is covered by
    ;; CONFLICT-TESTS.
  ;; skips-dep-duplicates
  ;; MM and DM already in dep; CG is new → only CG written to dep
  (let ((original (symbol-function 'vb::write-range))
        (dep-written :not-called))
    (unwind-protect
         (progn
           (setf (symbol-function 'vb::write-range)
                 (lambda (range values &key sheet-name)
                   (declare (ignore sheet-name))
                   (when (search "F" range)
                     (setf dep-written (mapcar #'car values)))))
           (let ((trip (parsed-trip :dgh '("MM" "DM") '())))
             (vb::write-passengers trip '("MM" "DM" "CG"))
             (expect (equal '("CG") dep-written))))
      (setf (symbol-function 'vb::write-range) original)))

  ;; skips-ret-duplicates
  ;; MM already in ret; CG is new → only CG written to ret
  (let ((original (symbol-function 'vb::write-range))
        (ret-written :not-called))
    (unwind-protect
         (progn
           (setf (symbol-function 'vb::write-range)
                 (lambda (range values &key sheet-name)
                   (declare (ignore sheet-name))
                   (when (search "G" range)
                     (setf ret-written (mapcar #'car values)))))
           (let ((trip (parsed-trip :dgh '() '("MM"))))
             (vb::write-passengers trip '("MM" "CG"))
             (expect (equal '("CG") ret-written))))
      (setf (symbol-function 'vb::write-range) original)))

  ;; skips-all-when-fully-present
  ;; MM in both dep and ret → zero writes
  (let ((original (symbol-function 'vb::write-range))
        (write-count 0))
    (unwind-protect
         (progn
           (setf (symbol-function 'vb::write-range)
                 (lambda (range values &key sheet-name)
                   (declare (ignore range values sheet-name))
                   (incf write-count)))
           (let ((trip (parsed-trip :dgh '("MM") '("MM"))))
             (vb::write-passengers trip '("MM"))
             (expect (= 0 write-count))))
      (setf (symbol-function 'vb::write-range) original)))

  ;; case-insensitive-dedup
  ;; "mm" matches "MM" already in dep → only CG written to dep
  (let ((original (symbol-function 'vb::write-range))
        (dep-written :not-called))
    (unwind-protect
         (progn
           (setf (symbol-function 'vb::write-range)
                 (lambda (range values &key sheet-name)
                   (declare (ignore sheet-name))
                   (when (search "F" range)
                     (setf dep-written (mapcar #'car values)))))
           (let ((trip (parsed-trip :dgh '("MM") '())))
             (vb::write-passengers trip '("mm" "CG"))
             (expect (equal '("CG") dep-written))))
      (setf (symbol-function 'vb::write-range) original)))

  ;; returns-trip
  ;; Return value should be the trip regardless
  (let ((original (symbol-function 'vb::write-range)))
    (unwind-protect
         (progn
           (setf (symbol-function 'vb::write-range)
                 (lambda (range values &key sheet-name)
                   (declare (ignore range values sheet-name))))
           (let* ((trip (parsed-trip :dgh '() '()))
                  (result (vb::write-passengers trip '("MM"))))
             (expect (eq trip result))))
      (setf (symbol-function 'vb::write-range) original))))

(deftest write-passengers-around-gaps (:suite van-booking)
  ;; Someone taken off a trip leaves a blank cell among its passengers.
  ;; Newcomers fill such a gap before going under the last passenger, and
  ;; nobody below the gap is written over: appending at the first passenger
  ;; row plus the count, as the writer did, wrote over JC here.
  ;; a newcomer fills the gap, and JC below it stays
  (expect (equal '(("F8:F8" (("DM"))) ("G8:G8" (("DM"))))
                 (recorded-writes
                  (lambda () (vb::write-passengers
                              (parsed-trip :dgh '("BW" "" "JC") '("BW" "" "JC"))
                              '("DM"))))))
  ;; the gap first, then under the last passenger, one write per run of rows
  (expect (equal '(("F8:F8" (("DM"))) ("F10:F11" (("GG") ("CG")))
                   ("G7:G9" (("DM") ("GG") ("CG"))))
                 (recorded-writes
                  (lambda () (vb::write-passengers
                              (parsed-trip :dgh '("BW" "" "JC") '())
                              '("DM" "GG" "CG"))))))
  ;; a blank row above the first passenger is left: the first drives
  (expect (equal '(("F9:F9" (("DM"))) ("G7:G7" (("DM"))))
                 (recorded-writes
                  (lambda () (vb::write-passengers
                              (parsed-trip :dgh '("" "BW") '())
                              '("DM"))))))
  ;; a note is not written over
  (expect (equal '(("F7:F7" (("DM"))) ("F9:F9" (("GG"))) ("G7:G8" (("DM") ("GG"))))
                 (recorded-writes
                  (lambda () (vb::write-passengers
                              (parsed-trip :dgh '("" "unavailable") '())
                              '("DM" "GG"))))))
  ;; no blank row left: nothing is written and nobody is added
  (let* ((ten '("AA" "BB" "CC" "DD" "EE" "FF" "GG" "HH" "II" "JJ"))
         (trip (parsed-trip :dgh ten '()))
         (result :not-called))
    (expect (equal '() (recorded-writes
                        (lambda () (setf result (vb::write-passengers trip '("DM")))))))
    (expect (not result))))

(deftest write-booking-around-a-note (:suite van-booking)
  ;; An empty vehicle can carry a note in its passenger rows: the LGH of
  ;; Wednesday December 2's second block on the "Nov 30-Dec 6" tab had
  ;; "unavailable" on its fourth.  A booking wrote its passengers from the
  ;; first passenger row down, over the note.
  (let ((slot (parsed-trip :lgh '("" "" "" "unavailable") '() :destination ""))
        (book (lambda (slot passengers)
                (lambda ()
                  (vb::write-booking slot 20260420 "Shrine" "5:00 pm" "8:00 pm"
                                     passengers :verify nil)))))
    ;; the passengers go round the note
    (expect (equal '(("I4" (("Shrine"))) ("I6" (("5:00 pm"))) ("J6" (("8:00 pm")))
                     ("I7:I9" (("BW") ("DM") ("CG"))) ("I11:I11" (("JC")))
                     ("J7:J10" (("BW") ("DM") ("CG") ("JC"))))
                   (recorded-writes (funcall book slot '("BW" "DM" "CG" "JC")))))
    ;; more than fit: nothing is written, the destination neither
    (let* ((ten '("AA" "BB" "CC" "DD" "EE" "FF" "GG" "HH" "II" "JJ"))
           (result :not-called))
      (expect (equal '() (recorded-writes
                          (lambda () (setf result (funcall (funcall book slot ten)))))))
      (expect (not result)))))

(deftest print-trip (:suite van-booking)
  ;; basic-format
  (let* ((tr (make-trip :day "Monday April 20" :date 20260420 :vehicle :dgh
                        :destination "SHMS" :departure "8:35 am"
                        :return-time "10:30 am"
                        :dep-passengers '("MM" "DM")
                        :sheet-name "Apr 20-26"))
         (output (with-output-to-string (s) (vb::print-trip tr s))))
    (expect (search "Monday April 20" output))
    (expect (search "DGH" output))
    (expect (search "SHMS" output))
    (expect (search "8:35 am" output))
    (expect (search "MM, DM" output))
    (expect (search "Apr 20-26" output)))

  ;; no-sheet-name
  (let* ((tr (make-trip :day "Monday" :vehicle :lgh
                        :destination "X" :departure "9 am"
                        :return-time "11 am"
                        :dep-passengers '()
                        :sheet-name nil))
         (output (with-output-to-string (s) (vb::print-trip tr s))))
    (expect (not (search "[" output)))))

;;; --- Run all tests ---

(deftest date-key (:suite van-booking)
  (expect (= 20260420 (vb::date-key (bn:parse-day "April 20 2026"))))
  (expect (= 20260101 (vb::date-key (bn:parse-day "January 1 2026"))))
  (expect (= 20251231 (vb::date-key (bn:parse-day "December 31 2025")))))

(deftest parse-week-range (:suite van-booking)
  ;; single-month
  (let ((year (local-time:timestamp-year (bn:today))))
    (multiple-value-bind (start end) (vb::parse-week-range "Apr 20-26")
      (expect (= (+ (* year 10000) 420) start))
      (expect (= (+ (* year 10000) 426) end))))
  ;; cross-month
  (let ((year (local-time:timestamp-year (bn:today))))
    (multiple-value-bind (start end) (vb::parse-week-range "Mar 30-Apr 5 (Holy wk)")
      (expect (= (+ (* year 10000) 330) start))
      (expect (= (+ (* year 10000) 405) end))))
  ;; trailing-whitespace
  (let ((year (local-time:timestamp-year (bn:today))))
    (multiple-value-bind (start end) (vb::parse-week-range "Apr 13-19 ")
      (expect (= (+ (* year 10000) 413) start))
      (expect (= (+ (* year 10000) 419) end))))
  ;; parse-week-range-no-match
  (multiple-value-bind (start end) (vb::parse-week-range "garbage")
    (expect (not start))
    (expect (not end)))
  ;; Right shape but the month word is not a month (a helper tab, say)
  (multiple-value-bind (start end) (vb::parse-week-range "Week 1-2")
    (expect (not start))
    (expect (not end))))

(deftest find-week-sheet (:suite van-booking)
  ;; Each child pins VB::*WEEKS* to *SAMPLE-WEEKS* so the lookup is
  ;; deterministic and never fetches the live tab list.
  ;; mid-week-match
  (let* ((vb::*weeks* *sample-weeks*)
         (year (local-time:timestamp-year (bn:today)))
         (target (bn:parse-day (format nil "April 22 ~D" year))))
    (expect (string= "Apr 20-26" (vb::find-week-sheet target))))
  ;; boundary-match-start
  (let* ((vb::*weeks* *sample-weeks*)
         (year (local-time:timestamp-year (bn:today)))
         (target (bn:parse-day (format nil "April 20 ~D" year))))
    (expect (string= "Apr 20-26" (vb::find-week-sheet target))))
  ;; boundary-match-end
  (let* ((vb::*weeks* *sample-weeks*)
         (year (local-time:timestamp-year (bn:today)))
         (target (bn:parse-day (format nil "April 26 ~D" year))))
    (expect (string= "Apr 20-26" (vb::find-week-sheet target))))
  ;; cross-month-match
  (let* ((vb::*weeks* *sample-weeks*)
         (year (local-time:timestamp-year (bn:today)))
         (target (bn:parse-day (format nil "April 1 ~D" year))))
    (expect (string= "Mar 30-Apr 5 (Holy wk)" (vb::find-week-sheet target))))
  ;; find-week-sheet-no-match
  (let* ((vb::*weeks* *sample-weeks*)
         (year (local-time:timestamp-year (bn:today)))
         (target (bn:parse-day (format nil "December 25 ~D" year))))
    (expect (not (vb::find-week-sheet target)))))

(defun call-with-mock-read-sheet (rows thunk)
  "Run THUNK with vb::read-sheet stubbed to return ROWS whatever sheet is asked for."
  (let ((original (symbol-function 'vb::read-sheet)))
    (unwind-protect
         (progn
           (setf (symbol-function 'vb::read-sheet)
                 (lambda (sheet-name)
                   (declare (ignore sheet-name))
                   rows))
           (funcall thunk))
      (setf (symbol-function 'vb::read-sheet) original))))

(deftest remind-driver-tests (:suite van-booking)
  ;; Each child pins VB::*WEEKS* to *SAMPLE-WEEKS* (which cover April 22) so
  ;; the sheet lookup is deterministic and never fetches the live tab list.
  ;; golden-path-multi-passenger
  (let* ((vb::*weeks* *sample-weeks*)
         (day-str (vb::format-booking-day (bn:parse-day "April 22")))
         (block (make-block (format nil "~A           ~A" day-str day-str)
                            '(:dgh "X location")
                            '(:dgh ("12:00 pm" "2:00 pm"))
                            '(:dgh (("BW" "CG" "GG") ("BW" "CG" "GG")))))
         (sheet (make-test-sheet block)))
    (call-with-mock-read-sheet sheet
                               (lambda ()
                                 (let ((result (remind-driver "BW" "April 22")))
                                   (expect (search "BW is the driver" result))
                                   ;; the vehicle to be driven is named
                                   (expect (search "BW is the driver of the DGH for a trip to X location departing at 12:00 pm"
                                                   result))
                                   (expect (search "X location" result))
                                   (expect (search "12:00 pm" result))
                                   (expect (search "CG, GG are passengers" result))))))

  ;; single-other-passenger-grammar
  (let* ((vb::*weeks* *sample-weeks*)
         (day-str (vb::format-booking-day (bn:parse-day "April 22")))
         (block (make-block (format nil "~A           ~A" day-str day-str)
                            '(:dgh "Pool")
                            '(:dgh ("8:00 am" "10:00 am"))
                            '(:dgh (("BW" "CG") ("BW" "CG")))))
         (sheet (make-test-sheet block)))
    (call-with-mock-read-sheet sheet
                               (lambda ()
                                 (let ((result (remind-driver "BW" "April 22")))
                                   (expect (search "CG is a passenger" result))
                                   (expect (not (search "are passengers" result)))))))

  ;; no-other-passengers-clause
  (let* ((vb::*weeks* *sample-weeks*)
         (day-str (vb::format-booking-day (bn:parse-day "April 22")))
         (block (make-block (format nil "~A           ~A" day-str day-str)
                            '(:dgh "SHMS")
                            '(:dgh ("12:35 pm" "2:35 pm"))
                            '(:dgh (("BW") ("BW")))))
         (sheet (make-test-sheet block)))
    (call-with-mock-read-sheet sheet
                               (lambda ()
                                 (let ((result (remind-driver "BW" "April 22")))
                                   (expect (search "with no other passengers" result))))))

  ;; multiple-trips-same-day
  (let* ((vb::*weeks* *sample-weeks*)
         (day-str (vb::format-booking-day (bn:parse-day "April 22")))
         (b1 (make-block (format nil "~A           ~A" day-str day-str)
                         '(:dgh "SHMS")
                         '(:dgh ("12:35 pm" "2:35 pm"))
                         '(:dgh (("BW") ("BW")))))
         (b2 (make-block ""
                         '(:lgh "Shrine")
                         '(:lgh ("5:35 pm" "8:00 pm"))
                         '(:lgh (("BW" "CG") ("BW" "CG")))))
         (sheet (make-test-sheet b1 b2)))
    (call-with-mock-read-sheet sheet
                               (lambda ()
                                 (let ((result (remind-driver "BW" "April 22")))
                                   (expect (search "SHMS" result))
                                   (expect (search "Shrine" result))
                                   ;; each trip with its own vehicle
                                   (expect (search "of the DGH for a trip to SHMS" result))
                                   (expect (search "of the LGH for a trip to Shrine" result))
                                   (expect (search "12:35 pm" result))
                                   (expect (search "5:35 pm" result))
                                   (expect (search "CG is a passenger" result))))))

  ;; driver-not-first-is-not-driver
  (let* ((vb::*weeks* *sample-weeks*)
         (day-str (vb::format-booking-day (bn:parse-day "April 22")))
         (block (make-block (format nil "~A           ~A" day-str day-str)
                            '(:dgh "SHMS")
                            '(:dgh ("8:00 am" "10:00 am"))
                            '(:dgh (("MM" "BW") ("MM" "BW")))))
         (sheet (make-test-sheet block)))
    (call-with-mock-read-sheet sheet
                               (lambda ()
                                 (let ((result (remind-driver "BW" "April 22")))
                                   (expect (search "BW is not driving" result))
                                   (expect (search day-str result))))))

  ;; driver-match-case-insensitive
  (let* ((vb::*weeks* *sample-weeks*)
         (day-str (vb::format-booking-day (bn:parse-day "April 22")))
         (block (make-block (format nil "~A           ~A" day-str day-str)
                            '(:dgh "SHMS")
                            '(:dgh ("8:00 am" "10:00 am"))
                            '(:dgh (("BW") ("BW")))))
         (sheet (make-test-sheet block)))
    (call-with-mock-read-sheet sheet
                               (lambda ()
                                 (let ((result (remind-driver "bw" "April 22")))
                                   ;; named as the sheet spells it
                                   (expect (search "BW is the driver" result))))))

  ;; no-sheet-covers-day
  (let ((vb::*weeks* *sample-weeks*)
        (called nil))
    (with-mocked-functions ((vb::read-sheet (lambda (sheet-name)
                                              (declare (ignore sheet-name))
                                              (setf called t)
                                              nil)))
      (let* ((year (local-time:timestamp-year (bn:today)))
             (result (remind-driver
                      "BW" (format nil "December 25 ~D" year))))
        (expect (search "No schedule sheet covers" result))
        (expect (not called))))))

(deftest view-schedule-tests (:suite van-booking)
  ;; split-range-phrase
  (multiple-value-bind (s e) (vb::split-range-phrase "today")
    (expect (string= "today" s))
    (expect (string= "today" e)))
  (multiple-value-bind (s e) (vb::split-range-phrase "tomorrow through Friday")
    (expect (string= "tomorrow" s))
    (expect (string= "Friday" e)))
  (multiple-value-bind (s e) (vb::split-range-phrase "Apr 20 to Apr 26")
    (expect (string= "Apr 20" s))
    (expect (string= "Apr 26" e)))
  (multiple-value-bind (s e) (vb::split-range-phrase "Apr 20 - Apr 26")
    (expect (string= "Apr 20" s))
    (expect (string= "Apr 26" e)))
  ;; case-insensitive
  (multiple-value-bind (s e) (vb::split-range-phrase "Monday TO Friday")
    (expect (string= "Monday" s))
    (expect (string= "Friday" e)))
  ;; only the first separator splits (limit 2)
  (multiple-value-bind (s e) (vb::split-range-phrase "Apr 20 to Apr 26 to Apr 30")
    (expect (string= "Apr 20" s))
    (expect (string= "Apr 26 to Apr 30" e)))
  ;; "and" / "&" join two periods (the /help example "this week and next week")
  (multiple-value-bind (s e) (vb::split-range-phrase "this week and next week")
    (expect (string= "this week" s))
    (expect (string= "next week" e)))
  (multiple-value-bind (s e) (vb::split-range-phrase "Saturday & Sunday")
    (expect (string= "Saturday" s))
    (expect (string= "Sunday" e)))
  ;; a period on its own is not split
  (multiple-value-bind (s e) (vb::split-range-phrase "next week")
    (expect (string= "next week" s))
    (expect (string= "next week" e)))
  ;; the sheet's own compact shape: a bare hyphen splits, and the month
  ;; named once carries to the side that omits it ("/view sept 19-22")
  (multiple-value-bind (s e) (vb::split-range-phrase "sept 19-22")
    (expect (string= "sept 19" s))
    (expect (string= "sept 22" e)))
  (multiple-value-bind (s e) (vb::split-range-phrase "September 19-22")
    (expect (string= "September 19" s))
    (expect (string= "September 22" e)))
  (multiple-value-bind (s e) (vb::split-range-phrase "Mar 30-Apr 5")
    (expect (string= "Mar 30" s))
    (expect (string= "Apr 5" e)))
  (multiple-value-bind (s e) (vb::split-range-phrase "19-22 sept")
    (expect (string= "sept 19" s))
    (expect (string= "sept 22" e)))
  (multiple-value-bind (s e) (vb::split-range-phrase "22nd-25th September")
    (expect (string= "September 22nd" s))
    (expect (string= "September 25th" e)))
  ;; the month also carries across a spaced separator
  (multiple-value-bind (s e) (vb::split-range-phrase "Apr 20 - 26")
    (expect (string= "Apr 20" s))
    (expect (string= "Apr 26" e)))
  (multiple-value-bind (s e) (vb::split-range-phrase "Apr 20 to 26")
    (expect (string= "Apr 20" s))
    (expect (string= "Apr 26" e)))
  ;; an en dash typed by a phone keyboard reads as a hyphen
  (multiple-value-bind (s e)
      (vb::split-range-phrase (format nil "Sept 19~a22" (code-char 8211)))
    (expect (string= "Sept 19" s))
    (expect (string= "Sept 22" e)))
  ;; numbers with no month are times far more often than dates: left whole
  (multiple-value-bind (s e) (vb::split-range-phrase "8-10")
    (expect (string= "8-10" s))
    (expect (string= "8-10" e)))

  ;; find-week-sheets-in-range
  (let ((vb::*weeks* *sample-weeks*)
        (year (local-time:timestamp-year (bn:today))))
    ;; Fully inside one week
    (expect (equal '("Apr 20-26")
                   (vb::find-week-sheets-in-range (+ (* year 10000) 421)
                                                  (+ (* year 10000) 424))))
    ;; Exact boundary
    (expect (equal '("Apr 20-26")
                   (vb::find-week-sheets-in-range (+ (* year 10000) 420)
                                                  (+ (* year 10000) 426))))
    ;; Spans two weeks
    (let ((result (vb::find-week-sheets-in-range (+ (* year 10000) 419)
                                                 (+ (* year 10000) 422))))
      (expect (member "Apr 13-19 " result :test #'string=))
      (expect (member "Apr 20-26" result :test #'string=)))
    ;; Out of range → empty
    (expect (equal '()
                   (vb::find-week-sheets-in-range (+ (* year 10000) 1225)
                                                  (+ (* year 10000) 1231)))))

  ;; format-short-date
  (expect (string= "Mon Apr 20" (vb::format-short-date "Monday April 20")))
  (expect (string= "Thu Jan 1"  (vb::format-short-date "Thursday January 1")))
  ;; Fallback on unparseable
  (expect (string= "garbage" (vb::format-short-date "garbage")))

  ;; vehicle-priority
  (expect (= 0 (vb::vehicle-priority :dgh)))
  (expect (= 1 (vb::vehicle-priority :lgh)))
  (expect (= 2 (vb::vehicle-priority :chevy)))
  (expect (= 3 (vb::vehicle-priority :personal)))
  ;; unknown vehicle sinks to bottom
  (expect (> (vb::vehicle-priority :bogus) 100))

  ;; departure-minutes
  (expect (= (+ (* 8 60) 35)   (vb::departure-minutes "8:35 am")))
  (expect (= (+ (* 12 60) 35)  (vb::departure-minutes "12:35 pm")))
  (expect (= (* 17 60)         (vb::departure-minutes "5:00 pm")))
  (expect (= 0                 (vb::departure-minutes "")))
  (expect (= 0                 (vb::departure-minutes nil)))
  ;; garbage → 0 (sort-safe default)
  (expect (= 0                 (vb::departure-minutes "not a time")))
  ;; ordering property: am < pm regardless of lexical order
  (expect (< (vb::departure-minutes "8:35 am")
             (vb::departure-minutes "12:35 pm")))
  (expect (< (vb::departure-minutes "12:35 pm")
             (vb::departure-minutes "5:35 pm")))

  ;; booked-trip-p
  (expect (vb::booked-trip-p (make-trip :destination "SHMS" :departure "")))
  (expect (vb::booked-trip-p (make-trip :destination "" :departure "8 am")))
  (expect (vb::booked-trip-p (make-trip :destination "SHMS" :departure "8 am")))
  (expect (not (vb::booked-trip-p (make-trip :destination "" :departure ""))))
  (expect (not (vb::booked-trip-p (make-trip :destination nil :departure nil))))

  ;; view-schedule-default-today
  ;; With an empty sheet, view-schedule says nothing is booked today.
  ;; Pins a week range covering every day of the year so the default
  ;; "today" always finds a sheet, whatever today's date is.
  (let ((vb::*weeks* '("Jan 1-Dec 31"))
        (sheet (make-test-sheet)))
    (call-with-mock-read-sheet sheet
                               (lambda ()
                                 (let ((out (view-schedule)))
                                   (expect (string= (format nil "Nothing is booked today (~a).~%"
                                                            (vb::short-date (bn:today)))
                                                    out))))))

  ;; view-schedule-renders-trips
  ;; Now is noon on Tuesday April 21 2026, the day before.
  (let* ((bn:*now* (local-time:encode-timestamp 0 0 0 12 21 4 2026))
         (day-str (vb::format-booking-day (bn:parse-day "April 22")))
         (block (make-block (format nil "~A           ~A" day-str day-str)
                            '(:dgh "SHMS")
                            '(:dgh ("8:35 am" "10:30 am"))
                            '(:dgh (("MM" "DM") ("MM" "DM")))))
         (sheet (make-test-sheet block)))
    (call-with-mock-read-sheet sheet
                               (lambda ()
                                 (let ((out (let ((vb::*weeks* *sample-weeks*))
                                              (view-schedule "April 22"))))
                                   ;; the phone list, not the table
                                   (expect (string= (format nil "*Tomorrow · Wed Apr 22*~%• *8:35–10:30 am* · SHMS · DGH~%      *MM*, DM~%")
                                                    out))
                                   ;; at 11 am on the day it is over, and struck through
                                   (let ((bn:*now* (local-time:encode-timestamp 0 0 0 11 22 4 2026)))
                                     (expect (string= (format nil "*Today · Wed Apr 22*~%• ~~8:35–10:30 am · SHMS · DGH~~~%      MM, DM~%")
                                                      (let ((vb::*weeks* *sample-weeks*))
                                                        (view-schedule "April 22")))))))))

  ;; view-schedule-no-sheet
  ;; Date out of any configured week → informative message, no fetch.
  (let* ((year (local-time:timestamp-year (bn:today)))
         (called nil)
         (original (symbol-function 'vb::read-sheet)))
    (unwind-protect
         (progn
           (setf (symbol-function 'vb::read-sheet)
                 (lambda (sheet-name)
                   (declare (ignore sheet-name))
                   (setf called t)
                   nil))
           (let ((out (let ((vb::*weeks* *sample-weeks*))
                        (view-schedule (format nil "December 25 ~D" year)))))
             (expect (search "No schedule sheet covers " out))
             (expect (not (search " to " out)))
             (expect (not called))))
      (setf (symbol-function 'vb::read-sheet) original)))

  ;; view-schedule-sort-order
  ;; Two trips same day, different departure times and vehicles.
  ;; Ensure 8:35 am (DGH) appears before 12:35 pm (LGH) even though
  ;; "12:35 pm" < "8:35 am" under naive string sort.
  (let* ((day-str (vb::format-booking-day (bn:parse-day "April 22")))
         (block (make-block (format nil "~A           ~A" day-str day-str)
                            '(:dgh "Morning" :lgh "Afternoon")
                            '(:dgh ("8:35 am" "10:30 am")
                              :lgh ("12:35 pm" "2:30 pm"))
                            '(:dgh (("MM") ("MM"))
                              :lgh (("DM") ("DM")))))
         (sheet (make-test-sheet block)))
    (call-with-mock-read-sheet sheet
                               (lambda ()
                                 (let* ((out (let ((vb::*weeks* *sample-weeks*))
                                               (view-schedule "April 22")))
                                        (morning-pos (search "Morning" out))
                                        (afternoon-pos (search "Afternoon" out)))
                                   (expect morning-pos)
                                   (expect afternoon-pos)
                                   (expect (< morning-pos afternoon-pos)))))))

(deftest format-schedule-list (:suite van-booking)
  ;; Now is noon on Monday April 20 2026.
  (let* ((bn:*now* (local-time:encode-timestamp 0 0 0 12 20 4 2026))
         (dash (string (code-char 8211)))
         (trips (list ;; back at 10 am, so over
                      (make-trip :day "Monday April 20" :date 20260420 :vehicle :dgh :destination "SHMS"
                                 :departure "8 am" :return-time "10 am"
                                 :dep-passengers '("MM" "DM") :ret-passengers '("MM" "DM"))
                      ;; different people come back; a long note is not shortened
                      (make-trip :day "Monday April 20" :date 20260420 :vehicle :lgh :destination "Bank"
                                 :departure "1 pm"
                                 :return-time "after reception (around 2:30 pm)"
                                 :dep-passengers '("DM") :ret-passengers '("DM" "BW"))
                      ;; nobody listed coming back, and no return time
                      (make-trip :day "Tuesday April 21" :date 20260421 :vehicle :chevy :destination "Pool"
                                 :departure "9 am" :return-time ""
                                 :dep-passengers '("CG"))
                      ;; a destination and nothing else
                      (make-trip :day "Tuesday April 21" :date 20260421 :vehicle :personal
                                 :destination "Airport" :departure "" :return-time "")
                      ;; a return time only, and no destination
                      (make-trip :day "Tuesday April 21" :date 20260421 :vehicle :dgh
                                 :destination "" :departure nil :return-time "5 pm"
                                 :ret-passengers '("BW"))))
         (lines (cl-ppcre:split "\\n" (vb::format-schedule-list trips))))
    ;; a blank line after every trip, each leg's driver in bold, the trip
    ;; that is over struck through and nothing in it bold
    (expect-equal (list "*Today · Mon Apr 20*"
                        "• ~8–10 am · SHMS · DGH~"
                        "      MM, DM"
                        ""
                        (format nil "• *1 pm ~a after reception (around 2:30 pm)* · Bank · LGH" dash)
                        "      out: *DM* · back: *DM*, BW"
                        ""
                        "*Tomorrow · Tue Apr 21*"
                        "• *9 am* · Pool · CHEVY"
                        "      out: *CG* · back: —"
                        ""
                        "• *no time* · Airport · PERSONAL"
                        ""
                        "• *back 5 pm* · DGH"
                        "      out: — · back: *BW*")
                  lines)
    ;; nothing struck through when asked not to
    (expect-equal (format nil "*Today · Mon Apr 20*~%• *8–10 am* · SHMS · DGH~%      *MM*, DM~%")
                  (vb::format-schedule-list (list (first trips)) :strike nil))
    ;; no line is wider than a phone shows without wrapping, the long note aside
    (dolist (line (remove-if (lambda (line) (search "reception" line)) lines))
      (expect (<= (length line) 36)))))

(defexperiment trip-times-are-short
    (:suite van-booking
     :factors ((times '(("8:35 am" "10:30 am" "8:35–10:30 am")
                        ("7 pm" "9 pm" "7–9 pm")
                        ("8:00 am" "10:00 am" "8–10 am")
                        ("19:00" "21:30" "7–9:30 pm")
                        ("noon" "1:30 pm" "12–1:30 pm")
                        ;; the halves differ, or the return is not after
                        ("11:00 am" "12:00 pm" "11 am – 12 pm")
                        ("9 am" "8 am" "9 am – 8 am")
                        ;; as written: a time that could be the evening, a
                        ;; note, a mark
                        ("9:30" "11:30 am" "9:30 – 11:30 am")
                        ("1 pm" "after reception (around 2:30 pm)"
                         "1 pm – after reception (around 2:30 pm)")
                        ("*12:30 pm" "2 pm" "*12:30 pm – 2 pm")
                        ("TBD" "" "TBD")
                        ;; one time, or none
                        ("11:00 am" "" "11 am")
                        ("" "5:00 pm" "back 5 pm")
                        (nil nil "no time"))))
     :claim "a trip's times say am or pm once when both are plain times of one half of the day, and are shown as written when not plain")
  (destructuring-bind (departure return-time shown) times
    (expect-equal shown (vb::trip-times (make-trip :departure departure :return-time return-time)))))

(defexperiment trips-over-are-past
    (:suite van-booking
     :factors ((trip '((20260419 "8 am" "10 am" t)
                       (20260421 "8 am" "10 am" nil)
                       ;; today, at noon
                       (20260420 "8 am" "10:30 am" t)
                       (20260420 "8 am" "2 pm" nil)
                       (20260420 "8 am" "after reception (around 2:30 pm)" nil)
                       (20260420 "8 am" "after lunch (around 11:30)" t)
                       (20260420 "11 am" "" t)
                       (20260420 "1 pm" "" nil)
                       ;; a time that cannot be read is not past
                       (20260420 "8 am" "TBD" nil)
                       (20260420 "" "" nil)
                       (nil "8 am" "10 am" nil))))
     :claim "a trip is over when its day is past, or it is today and it is back, or gone when it has no return")
  (destructuring-bind (date departure return-time over) trip
    (let ((bn:*now* (local-time:encode-timestamp 0 0 0 12 20 4 2026)))
      (expect-equal over (vb::trip-over-p (make-trip :date date :departure departure
                                                     :return-time return-time))))))

(deftest around-new-year (:suite van-booking)
  ;; The tab "Dec 28-Jan 3" ran from this December to last January, so no day
  ;; was on it: no reminder of its trips was sent and /view had no sheet.
  (let ((tabs '("Dec 21-27" "Dec 28-Jan 3" "Jan 4-10"))
        (sheet (make-test-sheet
                (make-block "Thursday December 31           Thursday December 31"
                            '(:dgh "SHMS") '(:dgh ("8 am" "10 am")) '(:dgh (("BW") ("BW"))))
                (make-block "Saturday January 2           Saturday January 2"
                            '(:lgh "Shrine") '(:lgh ("5 pm" "8 pm")) '(:lgh (("CG") ("CG")))))))
    (loop for (day month year today) in '((30 12 2026 nil) (31 12 2026 "SHMS")
                                          (1 1 2027 nil) (2 1 2027 "Shrine"))
          do (let ((bn:*now* (local-time:encode-timestamp 0 0 0 7 day month year))
                   (vb::*weeks* tabs)
                   (said (format nil "on ~D-~D-~D" year month day)))
               (flet ((range (tab) (multiple-value-list (vb::parse-week-range tab))))
                 (expect-equal '(20261221 20261227) (range "Dec 21-27") :description said)
                 (expect-equal '(20261228 20270103) (range "Dec 28-Jan 3") :description said)
                 (expect-equal '(20270104 20270110) (range "Jan 4-10") :description said))
               (expect-equal "Dec 28-Jan 3" (vb::find-week-sheet (bn:today)) :description said)
               (expect-equal 20270102 (vb::date-key (bn:parse-day "January 2")) :description said)
               (with-mocked-functions ((vb::read-sheet
                                        (lambda (name)
                                          (if (string= name "Dec 28-Jan 3") sheet (make-test-sheet)))))
                 ;; the scheduler's lookup
                 (multiple-value-bind (trips tab) (vb:todays-trips)
                   (expect-equal "Dec 28-Jan 3" tab :description said)
                   (expect-equal today (let ((trip (find-if #'vb::booked-trip-p trips)))
                                         (and trip (trip-destination trip)))
                                 :description said))
                 ;; /view, however the days are said; neither trip is over yet
                 (dolist (phrase '("Dec 31 to Jan 2" "Dec 28-Jan 3" "12/31 to 1/2"
                                   "Dec 31 2026 to Jan 2 2027"))
                   (let ((view (let ((*standard-output* (make-broadcast-stream)))
                                 (view-schedule phrase))))
                     (expect (search "Thu Dec 31" view) (format nil "~A ~A" phrase said))
                     (expect (search "Sat Jan 2" view) (format nil "~A ~A" phrase said))
                     (expect (< (search "Dec 31" view) (search "Jan 2" view)))))
                 ;; and a booking lands on the day it names
                 (let ((proposal (vb:propose-natural "BW to the dentist on January 2 from 9 am to 11 am")))
                   (expect-equal 20270102 (vb:proposal-date proposal) :description said)
                   (expect-equal "Saturday January 2" (vb:proposal-day proposal) :description said)
                   (expect-equal "Dec 28-Jan 3" (trip-sheet-name (vb::proposal-slot proposal))
                                 :description said)))))))

(deftest labels-are-dated-by-their-tab (:suite van-booking)
  (expect-equal 20261231 (vb::label-key "Thursday December 31" 20261228 20270103))
  (expect-equal 20270103 (vb::label-key "Sunday January 3" 20261228 20270103))
  (expect-equal 20270103 (vb::label-key "Sun January 3rd" 20261228 20270103))
  ;; without a tab's range, the year nearest today (April 8 2026)
  (expect-equal 20260420 (vb::label-key "Monday April 20"))
  ;; a weekday that is not the date's: the block's day is not known
  (expect-equal nil (vb::label-key "Friday January 3" 20261228 20270103))
  (expect-equal nil (vb::label-key "Monday April 20" 20270419 20270425))
  ;; no date
  (dolist (label '("Monday" "" "Week of the 16th" "garbage words here" "Monday April 31"))
    (expect-equal nil (vb::label-key label) :description label))
  ;; a block without a label has the day, and the date, of the one before
  (expect-equal '(20260409)
                (remove-duplicates (mapcar #'vb:trip-date
                                           (vb::parse-schedule (two-block-day)
                                                               :sheet-name "Apr 6-12"))))
  ;; a tab's name that runs past its month's end
  (expect-equal '(20261124 20261130)
                (let ((bn:*now* (local-time:encode-timestamp 0 0 0 12 20 11 2026)))
                  (multiple-value-list (vb::parse-week-range "Nov 24-31")))))

(deftest ranges-without-a-year (:suite van-booking)
  (flet ((reads-as (now start end phrase)
           (let ((bn:*now* (destructuring-bind (day month year) now
                             (local-time:encode-timestamp 0 0 0 12 day month year))))
             (expect-equal (list start end)
                           (mapcar (lambda (day) (and day (vb::date-key day)))
                                   (multiple-value-list (vb::range-phrase-dates phrase)))
                           :description phrase))))
    (let ((now '(30 12 2026)))
      (reads-as now 20270101 20270131 "January")
      (reads-as now 20261201 20261231 "December")
      (reads-as now 20261230 20270115 "today to January 15")
      (reads-as now 20261201 20270131 "December to January")
      ;; since then, not from then on
      (reads-as now 20260501 20261230 "May 1 to today")
      (reads-as now 20270301 20270301 "March 1"))
    (let ((now '(2 1 2027)))
      (reads-as now 20261201 20261231 "December")
      (reads-as now 20261228 20270102 "Dec 28 to today"))
    (let ((now '(22 4 2026)))
      ;; the other way round
      (reads-as now 20260420 20260426 "Apr 26 to Apr 20")
      (reads-as now 20260101 20261231 "Jan 1 to Dec 31"))))

(deftest day-labels (:suite van-booking)
  (let ((bn:*now* (local-time:encode-timestamp 0 0 0 12 20 4 2026)))
    (flet ((label (date) (vb::day-label (make-trip :day "as the sheet has it" :date date))))
      (expect-equal "Today · Mon Apr 20" (label 20260420))
      (expect-equal "Tomorrow · Tue Apr 21" (label 20260421))
      (expect-equal "Wed Apr 22" (label 20260422))
      (expect-equal "Sun Apr 19" (label 20260419))
      (expect-equal "Tue Apr 20" (label 20270420))
      (expect-equal "as the sheet has it" (label nil)))))

(deftest phrase-date-range-tests (:suite van-booking)
  ;; Pinned to Wednesday April 22 2026 so the sample sheets "Apr 20-26" and
  ;; "Apr 27-May 3" are the ones in play, whatever today is.
  (let ((bn:*now* (local-time:encode-timestamp 0 0 0 12 22 4 2026))
        (vb::*weeks* *sample-weeks*))
    ;; week phrases cover the sheet's Monday-to-Sunday week
    (multiple-value-bind (s e) (vb::phrase-date-range "this week")
      (expect (= 20260420 (vb::date-key s)))
      (expect (= 20260426 (vb::date-key e))))
    (multiple-value-bind (s e) (vb::phrase-date-range "next week")
      (expect (= 20260427 (vb::date-key s)))
      (expect (= 20260503 (vb::date-key e))))
    (multiple-value-bind (s e) (vb::phrase-date-range "last week")
      (expect (= 20260413 (vb::date-key s)))
      (expect (= 20260419 (vb::date-key e))))
    ;; filler around "week" is ignored: these all mean this Monday to Sunday
    (dolist (p '("the week" "the whole week" "whole week" "week" "all week"
                 "all of this week" "this whole week" "the entire week"
                 "all week long" "The Whole Week"))
      (multiple-value-bind (s e) (vb::phrase-date-range p)
        (expect (equal 20260420 (and s (vb::date-key s))) (format nil "start of ~s" p))
        (expect (equal 20260426 (and e (vb::date-key e))) (format nil "end of ~s" p))))
    (dolist (p '("the whole of next week" "all of next week" "the coming week"
                 "the following week"))
      (multiple-value-bind (s e) (vb::phrase-date-range p)
        (expect (equal 20260427 (and s (vb::date-key s))) (format nil "start of ~s" p))
        (expect (equal 20260503 (and e (vb::date-key e))) (format nil "end of ~s" p))))
    (multiple-value-bind (s e) (vb::phrase-date-range "the previous week")
      (expect (= 20260413 (vb::date-key s)))
      (expect (= 20260419 (vb::date-key e))))
    ;; "the rest of the week" starts today (a Wednesday) and still ends Sunday
    (multiple-value-bind (s e) (vb::phrase-date-range "the rest of the week")
      (expect (= 20260422 (vb::date-key s)))
      (expect (= 20260426 (vb::date-key e))))
    ;; a weekend is the Saturday and Sunday of the same Monday-to-Sunday week
    (multiple-value-bind (s e) (vb::phrase-date-range "the weekend")
      (expect (= 20260425 (vb::date-key s)))
      (expect (= 20260426 (vb::date-key e))))
    (multiple-value-bind (s e) (vb::phrase-date-range "next weekend")
      (expect (= 20260502 (vb::date-key s)))
      (expect (= 20260503 (vb::date-key e))))
    ;; anything else is left to PARSE-DAY
    (expect (not (vb::period-phrase-range "Wednesday")))
    (expect (not (vb::period-phrase-range "weekly")))
    (expect (not (vb::period-phrase-range "the week after next")))
    (expect (not (vb::period-phrase-range "monthly")))
    (expect (not (vb::period-phrase-range "the month after next")))
    (expect (not (vb::period-phrase-range "May 5")))
    ;; a month covers its first to its last day; a month by name is this
    ;; year's unless the phrase gives one
    (loop for (p start end) in '(("this month" 20260401 20260430)
                                 ("the whole month" 20260401 20260430)
                                 ("all month" 20260401 20260430)
                                 ("next month" 20260501 20260531)
                                 ("the following month" 20260501 20260531)
                                 ("last month" 20260301 20260331)
                                 ("the rest of the month" 20260422 20260430)
                                 ("May" 20260501 20260531)
                                 ("all of May" 20260501 20260531)
                                 ("Sept." 20260901 20260930)
                                 ("May 2027" 20270501 20270531)
                                 ("the rest of April" 20260422 20260430)
                                 ("the rest of May" 20260501 20260531))
          do (multiple-value-bind (s e) (vb::phrase-date-range p)
               (expect (equal start (and s (vb::date-key s))) (format nil "start of ~s" p))
               (expect (equal end (and e (vb::date-key e))) (format nil "end of ~s" p))
               (expect (vb:date-range-phrase-p p) (format nil "readable ~s" p))))
    ;; a single day is a one-day window
    (multiple-value-bind (s e) (vb::phrase-date-range "today")
      (expect (= 20260422 (vb::date-key s)))
      (expect (= 20260422 (vb::date-key e))))
    (multiple-value-bind (s e) (vb::phrase-date-range "tomorrow")
      (expect (= 20260423 (vb::date-key s)))
      (expect (= 20260423 (vb::date-key e))))
    (multiple-value-bind (s e) (vb::phrase-date-range "Apr 20")
      (expect (= 20260420 (vb::date-key s)))
      (expect (= 20260420 (vb::date-key e))))
    (multiple-value-bind (s e) (vb::phrase-date-range "Saturday")
      (expect (= 20260425 (vb::date-key s)))
      (expect (= 20260425 (vb::date-key e))))
    ;; a day reads as it does in a booking (BOOKING-NLP:NORMALIZE-DAY-PHRASE):
    ;; "coming" and "upcoming" are filler, a weekday beside a month-day is
    ;; dropped rather than believed, a slash date means this year
    (dolist (p '("this coming Tuesday" "the coming Tuesday" "upcoming Tuesday"
                 "this upcoming Tues" "Tuesday April 28" "Tue, Apr 28th"))
      (multiple-value-bind (s e) (vb::phrase-date-range p)
        (expect (equal 20260428 (and s (vb::date-key s))) (format nil "start of ~s" p))
        (expect (equal 20260428 (and e (vb::date-key e))) (format nil "end of ~s" p)))
      (expect (vb:date-range-phrase-p p) (format nil "readable ~s" p)))
    (multiple-value-bind (s e) (vb::phrase-date-range "4/24")
      (expect (= 20260424 (vb::date-key s)))
      (expect (= 20260424 (vb::date-key e))))
    (multiple-value-bind (s e) (vb::phrase-date-range "the day after tomorrow")
      (expect (= 20260424 (vb::date-key s)))
      (expect (= 20260424 (vb::date-key e))))
    (multiple-value-bind (s e) (vb::phrase-date-range "in 3 days")
      (expect (= 20260425 (vb::date-key s)))
      (expect (= 20260425 (vb::date-key e))))
    (expect (not (vb::phrase-date-range "gibberish nonsense")))
    (expect (not (vb:date-range-phrase-p "gibberish nonsense")))
    ;; one day with nothing booked is named, today and tomorrow as such
    (call-with-mock-read-sheet (make-test-sheet)
                               (lambda ()
                                 (expect-equal (format nil "Nothing is booked today (Wed Apr 22).~%")
                                               (view-schedule "today"))
                                 (expect-equal (format nil "Nothing is booked tomorrow (Thu Apr 23).~%")
                                               (view-schedule "tomorrow"))
                                 (expect-equal (format nil "Nothing is booked on Fri Apr 24.~%")
                                               (view-schedule "Friday"))))
    ;; the /help example: both weeks' sheets are read and the window is labelled
    (let ((sheets-read '()))
      (with-mocked-functions ((vb::read-sheet (lambda (sheet-name)
                                                (push sheet-name sheets-read)
                                                (make-test-sheet))))
        (let ((out (view-schedule "this week and next week")))
          (expect (search "Nothing is booked from Mon Apr 20 to Sun May 3." out))
          (expect (equal '("Apr 20-26" "Apr 27-May 3") (reverse sheets-read))))))
    ;; a month reads every week sheet that overlaps it
    (let ((sheets-read '()))
      (with-mocked-functions ((vb::read-sheet (lambda (sheet-name)
                                                (push sheet-name sheets-read)
                                                (make-test-sheet))))
        (let ((out (view-schedule "this month")))
          (expect (search "Nothing is booked from Wed Apr 1 to Thu Apr 30." out))
          (expect (equal '("Mar 30-Apr 5 (Holy wk)" "Apr 6-12" "Apr 13-19 " "Apr 20-26" "Apr 27-May 3")
                         (reverse sheets-read))))))
    ;; the phrases that once failed in Slack ("/view the whole week",
    ;; "/view the week") read as this week end to end
    (call-with-mock-read-sheet (make-test-sheet)
                               (lambda ()
                                 (dolist (p '("the whole week" "the week" "all week"))
                                   (expect (search "from Mon Apr 20 to Sun Apr 26"
                                                   (view-schedule p)) (format nil "view-schedule ~s" p)))
                                 (expect (search "from Wed Apr 22 to Sun Apr 26"
                                                 (view-schedule "the rest of the week")))
                                 (expect (search "from Sat Apr 25 to Sun May 3"
                                                 (view-schedule "the weekend and next week")))))
    ;; the compact shape the sheet's tabs use, which "/view sept 19-22" once
    ;; failed on: the month carries across the hyphen either way round
    (call-with-mock-read-sheet (make-test-sheet)
                               (lambda ()
                                 (dolist (p '("Apr 20-26" "Apr 20 - 26" "Apr 20-Apr 26"
                                              "20-26 Apr" "April 20-26"))
                                   (expect (search "from Mon Apr 20 to Sun Apr 26"
                                                   (view-schedule p)) (format nil "view-schedule ~s" p)))
                                 (expect (search "from Mon Mar 30 to Sun Apr 5"
                                                 (view-schedule "Mar 30-Apr 5")))))
    ;; a reversed range still works, and an unreadable one names the whole phrase
    (call-with-mock-read-sheet (make-test-sheet)
                               (lambda ()
                                 (expect (search "from Mon Apr 20 to Sun Apr 26"
                                                 (view-schedule "Apr 26 to Apr 20")))))
    (let ((c (handler-case (progn (view-schedule "this week and nonsense") nil)
               (error (c) c))))
      (expect c)
      (expect (search "this week and nonsense" (princ-to-string c))))))

(deftest trips-and-destinations (:suite van-booking)
  ;; known-initials-from-both-legs
  (expect (equal '("MM" "DM" "CG")
                 (vb::known-initials
                  (list (make-trip :dep-passengers '("MM" "DM") :ret-passengers '("MM" "cg"))
                        ;; a note in a passenger cell is not initials
                        (make-trip :dep-passengers '("DM" "back late"))))))
  (expect (equal '() (vb::known-initials '())))

  ;; known-destinations-are-deduplicated
  (expect (equal '("SHMS" "Shrine")
                 (vb::known-destinations
                  (list (make-trip :destination "SHMS")
                        (make-trip :destination "")
                        (make-trip :destination "Shrine")
                        (make-trip :destination "shms")
                        (make-trip :destination nil)))))
  (expect (equal '() (vb::known-destinations '())))

  ;; fetch-all-trips-reads-every-week
  (let ((reads '())
        (block (make-block "Monday April 20           Monday April 20"
                           '(:dgh "SHMS") '(:dgh ("8 am" "10 am")) '(:dgh (("MM") ("MM"))))))
    (with-mocked-functions ((vb::read-sheet (lambda (sheet-name)
                                              (push sheet-name reads)
                                              (make-test-sheet block))))
      (let ((vb::*weeks* '("Apr 13-19 " "Apr 20-26")))
        (let ((trips (vb::fetch-all-trips)))
          (expect (equal '("Apr 13-19 " "Apr 20-26") (reverse reads)))
          ;; 4 vehicles x 1 block x 2 weeks
          (expect (= 8 (length trips)))
          (expect (equal '("Apr 13-19 " "Apr 20-26")
                         (remove-duplicates (mapcar #'trip-sheet-name trips) :test #'string= :from-end t)))))
      (setf reads '())
      (let ((trips (vb::fetch-all-trips :week "Apr 6-12")))
        (expect (equal '("Apr 6-12") reads))
        (expect (= 4 (length trips)))))))

(defun sheet-with-shms ()
  "A one-block sheet for \"Thursday April 9\" with MM on the DGH SHMS trip."
  (make-test-sheet
   (make-block "Thursday April 9           Thursday April 9"
               '(:dgh "SHMS") '(:dgh ("8:35 am" "10:30 am")) '(:dgh (("MM") ("MM"))))))

(defun empty-sheet ()
  "A one-block sheet for \"Thursday April 9\" with every vehicle free."
  (make-test-sheet
   (make-block "Thursday April 9           Thursday April 9" '() '() '())))

(defun full-day-sheet ()
  "A one-block sheet for \"Thursday April 9\" with every auto-assignable
vehicle booked from 8 to 9."
  (make-test-sheet
   (make-block "Thursday April 9           Thursday April 9"
               '(:dgh "A" :lgh "B" :chevy "C")
               '(:dgh ("8 am" "9 am") :lgh ("8 am" "9 am") :chevy ("8 am" "9 am"))
               '(:dgh (("MM") ("MM")) :lgh (("DM") ("DM")) :chevy (("CG") ("CG"))))))

(defun call-recording-writes (thunk &key sheet)
  "Run THUNK with WRITE-RANGE and READ-RANGE mocked and *STANDARD-OUTPUT*
captured.  Returns (values OUTPUT WRITES READS); WRITES is a list of (range
values sheet-name) in call order and READS the sheet names READ-RANGE was
asked for.  SHEET is the row list every read answers with, and every test that
writes needs one: the sheet being written is re-read immediately beforehand
(VB::REFRESH-TRIP), so leaving it out would reach the network."
  (let ((writes '()) (reads '()))
    (let ((out (with-output-to-string (*standard-output*)
                 (with-mocked-functions ((vb::write-range
                                          (lambda (range values &key sheet-name)
                                            (push (list range values sheet-name) writes)))
                                         (vb::read-sheet
                                          (lambda (sheet-name)
                                            (push sheet-name reads)
                                            sheet)))
                   (funcall thunk)))))
      (values out (nreverse writes) (nreverse reads)))))

(deftest book-tests (:suite van-booking)
  ;; Fixtures (see SHEET-WITH-SHMS / EMPTY-SHEET): one block for
  ;; "Thursday April 9" starting at sheet row 3.  DGH occupies columns F (dep)
  ;; and G (ret); passengers start at row 7.
  ;; joins-existing-trip-without-times
  (let ((trips (vb::parse-schedule (sheet-with-shms) :sheet-name "test-sheet")))
    (multiple-value-bind (out writes)
        (call-recording-writes
         (lambda () (vb:book 20260409 "SHMS" '("GG") :trips trips))
         :sheet (sheet-with-shms))
      (expect (search "Added GG to DGH SHMS trip" out))
      ;; MM already occupies row 7, so GG goes to row 8 in both columns
      (expect (equal '(("F8:F8" (("GG")) "test-sheet")
                       ("G8:G8" (("GG")) "test-sheet"))
                     writes))))

  ;; trips-argument-skips-the-initial-read
  ;; :TRIPS skips FETCH-ALL-TRIPS, which would read every week sheet.  The
  ;; one sheet being written is still read once, immediately before the
  ;; write, so a snapshot taken minutes ago cannot decide where the
  ;; passengers land (VB::REFRESH-TRIP).
  (let ((trips (vb::parse-schedule (sheet-with-shms) :sheet-name "test-sheet")))
    (multiple-value-bind (out writes reads)
        (call-recording-writes
         (lambda () (vb:book 20260409 "SHMS" '("GG") :trips trips))
         :sheet (sheet-with-shms))
      (declare (ignore out))
      (expect (equal '("test-sheet") reads))
      (expect (equal '("F8:F8" "G8:G8") (mapcar #'first writes)))))

  ;; week-argument-reads-one-sheet
  (multiple-value-bind (out writes reads)
      (call-recording-writes
       (lambda () (vb:book 20260409 "SHMS" '("GG") :week "Apr 6-12"))
       :sheet (sheet-with-shms))
    (declare (ignore out))
    ;; the named week sheet, then that same sheet again before writing
    (expect (equal '("Apr 6-12" "Apr 6-12") reads))
    (expect (equal '("F8:F8" "G8:G8") (mapcar #'first writes)))
    (expect (equal '("Apr 6-12" "Apr 6-12") (mapcar #'third writes))))

  ;; creates-new-booking-with-times
  (let ((trips (vb::parse-schedule (empty-sheet) :sheet-name "test-sheet")))
    (multiple-value-bind (out writes)
        (call-recording-writes
         (lambda ()
           (vb:book 20260409 "Dentist" '("BW" "CG")
                    :dep-time "8:00 am" :ret-time "10:00 am" :trips trips))
         :sheet (empty-sheet))
      (expect (search "Created DGH booking" out))
      (expect (equal '(("F4" (("Dentist")) "test-sheet")
                       ("F6" (("8:00 am")) "test-sheet")
                       ("G6" (("10:00 am")) "test-sheet")
                       ("F7:F8" (("BW") ("CG")) "test-sheet")
                       ("G7:G8" (("BW") ("CG")) "test-sheet"))
                     writes))))

  ;; vehicle-override-uses-that-vehicles-columns
  (let ((trips (vb::parse-schedule (empty-sheet) :sheet-name "test-sheet")))
    (multiple-value-bind (out writes)
        (call-recording-writes
         (lambda ()
           (vb:book 20260409 "Dentist" '("BW")
                    :dep-time "8:00 am" :ret-time "10:00 am"
                    :vehicle :chevy :trips trips))
         :sheet (empty-sheet))
      (expect (search "Created CHEVY booking" out))
      (expect (equal '("C4" "C6" "D6" "C7:C7" "D7:D7") (mapcar #'first writes)))))

  ;; missing-both-times-signals-booking-incomplete
  (let* ((trips (vb::parse-schedule (empty-sheet) :sheet-name "test-sheet"))
         (c (handler-case
                (progn (vb:book 20260409 "Dentist" '("BW") :trips trips) nil)
              (bn:booking-incomplete (c) c))))
    (expect c)
    (expect (equal '(:dep-time :ret-time) (bn:booking-incomplete-missing c)))
    (expect (string= "Dentist" (getf (bn:booking-incomplete-understood c) :destination)))
    (expect (string= "Thursday April 9" (getf (bn:booking-incomplete-understood c) :day)))
    (expect (equal '("BW") (getf (bn:booking-incomplete-understood c) :passengers)))
    (expect (search "No existing trip to Dentist on Thursday April 9"
                    (bn:booking-incomplete-preamble c)))
    (expect (search "Please re-send" (princ-to-string c))))

  ;; missing-one-time-names-only-that-one
  (let* ((trips (vb::parse-schedule (empty-sheet) :sheet-name "test-sheet"))
         (c (handler-case
                (progn (vb:book 20260409 "Dentist" '("BW")
                                :dep-time "8:00 am" :vehicle :lgh :trips trips)
                       nil)
              (bn:booking-incomplete (c) c))))
    (expect (equal '(:ret-time) (bn:booking-incomplete-missing c)))
    (expect (string= "8:00 am" (getf (bn:booking-incomplete-understood c) :dep-time)))
    (expect (eq :lgh (getf (bn:booking-incomplete-understood c) :vehicle))))

  ;; no-empty-slot-reports-and-returns-nil
  ;; Every van is booked for the day, and the request is for a window none
  ;; of them overlaps: the day is simply out of blocks, which is a
  ;; different answer from a van being on the road (see CONFLICT-TESTS).
  (let* ((sheet (full-day-sheet))
         (trips (vb::parse-schedule sheet :sheet-name "test-sheet")))
    (multiple-value-bind (out writes)
        (call-recording-writes
         (lambda ()
           (expect (not (vb:book 20260409 "Dentist" '("BW")
                                 :dep-time "10:00 am" :ret-time "11:00 am" :trips trips)))))
      (expect (search "No available vehicle slots" out))
      (expect (equal '() writes))))

  ;; overlapping-a-full-day-names-the-vans-that-are-out
  (let* ((sheet (full-day-sheet))
         (trips (vb::parse-schedule sheet :sheet-name "test-sheet")))
    (multiple-value-bind (out writes)
        (call-recording-writes
         (lambda ()
           (expect (not (vb:book 20260409 "Dentist" '("BW")
                                 :dep-time "8:00 am" :ret-time "10:00 am" :trips trips)))))
      (expect (search "No vehicle is free" out))
      (expect (not (search "No available vehicle slots" out)))
      (expect (equal '() writes)))))

(deftest day-without-a-sheet-reports-it (:suite van-booking)
  ;; Only "Thursday April 9" is on the sheet, so a booking for another day
  ;; names the missing sheet instead of claiming every vehicle is taken (with
  ;; times) or asking for times (without them).
  (let ((trips (vb::parse-schedule (empty-sheet) :sheet-name "test-sheet")))
    (multiple-value-bind (out writes)
        (call-recording-writes
         (lambda ()
           (expect (not (vb:book 20261020 "Dentist" '("BW")
                                 :dep-time "8:00 am" :ret-time "10:00 am" :trips trips)))
           (expect (not (vb:book 20261020 "Dentist" '("BW") :trips trips)))))
      (expect (search "No schedule sheet covers Tuesday October 20" out))
      (expect (not (search "No available vehicle slots" out)))
      (expect (equal '() writes)))))

(defun block-spacer ()
  "One blank row between two blocks of a fixture sheet.  PARSE-SCHEDULE takes
a block's start row from where its header is, MAKE-BLOCK builds 14 rows and
the sheet's blocks are 15 apart, so one spacer after a block puts the next
one on the row the real sheet has it on.  Each spacer beyond that stands for
a row somebody inserted by hand."
  (list (make-list 13 :initial-element "")))

(defun two-block-day (&key (dests '(:dgh "SHMS"))
                        (times '(:dgh ("8:00 am" "11:00 am")))
                        (pax '(:dgh (("MM") ("MM")))))
  "Two blocks for \"Thursday April 9\": the first booked as DESTS/TIMES/PAX
say, the second blank throughout.  The second block's header leaves column A
empty, which is how the sheet carries a day across a second block
(EXTRACT-DAY-FROM-HEADER).  Block start rows come out 3 and 18."
  (make-test-sheet
   (make-block "Thursday April 9           Thursday April 9" dests times pax)
   (block-spacer)
   (make-block "" '() '() '())))

(defun shifted-two-block-day ()
  "TWO-BLOCK-DAY with two rows inserted under the first block, so that the
second block's header is on sheet row 20 instead of 18: the shape of the
\"Oct 5-11\" tab when a booking for Sunday's second block was written two
rows too high."
  (make-test-sheet
   (make-block "Thursday April 9           Thursday April 9"
               '(:dgh "SHMS") '(:dgh ("8:00 am" "11:00 am")) '(:dgh (("MM") ("MM"))))
   (block-spacer) (block-spacer) (block-spacer)
   (make-block "" '() '() '())))

(deftest conflict-tests (:suite van-booking)
  ;; Nothing is written over a conflict: a van already out at that time, a
  ;; passenger already on an overlapping trip, or a slot booked by somebody
  ;; else since the schedule was read.  TWO-BLOCK-DAY supplies the day with a
  ;; second, blank block, which is the only way the sheet holds the same van
  ;; twice in one day.

  ;; named-vehicle-out-at-that-time-is-refused
  (let ((trips (vb::parse-schedule (two-block-day) :sheet-name "test-sheet")))
    (multiple-value-bind (out writes)
        (call-recording-writes
         (lambda ()
           (expect (not (vb:book 20260409 "Dentist" '("BW")
                                 :dep-time "9:00 am" :ret-time "10:00 am"
                                 :vehicle :dgh :trips trips))))
         :sheet (two-block-day))
      (expect (search "No vehicle is free" out))
      (expect (search "SHMS" out))
      (expect (equal '() writes))))

  ;; auto-selection-passes-over-a-van-that-is-out
  ;; The DGH's second-block slot is blank, but the DGH is on the road from
  ;; 8 to 11, so the LGH takes the trip.
  (let ((trips (vb::parse-schedule (two-block-day) :sheet-name "test-sheet")))
    (multiple-value-bind (out writes)
        (call-recording-writes
         (lambda ()
           (vb:book 20260409 "Dentist" '("BW")
                    :dep-time "9:00 am" :ret-time "10:00 am" :trips trips))
         :sheet (two-block-day))
      (expect (search "Created LGH booking" out))
      (expect (equal '("I4" "I6" "J6" "I7:I7" "J7:J7") (mapcar #'first writes)))))

  ;; the-same-van-again-once-it-is-back
  ;; Windows are half-open: the DGH is due back at 11:00 and may go out
  ;; again at 11:00, into the day's second block (start row 18).
  (let ((trips (vb::parse-schedule (two-block-day) :sheet-name "test-sheet")))
    (multiple-value-bind (out writes)
        (call-recording-writes
         (lambda ()
           (vb:book 20260409 "Dentist" '("BW")
                    :dep-time "11:00 am" :ret-time "1:00 pm"
                    :vehicle :dgh :trips trips))
         :sheet (two-block-day))
      (expect (search "Created DGH booking" out))
      (expect (equal '("F19" "F21" "G21" "F22:F22" "G22:G22") (mapcar #'first writes)))))

  ;; a-block-moved-down-is-written-where-it-is
  ;; The incident this guards against: two rows had been inserted under
  ;; Sunday's first block on the "Oct 5-11" tab, and a booking for the
  ;; second block, placed by counting blocks, went two rows too high --
  ;; the times into the destination row and the passengers over the
  ;; "Dep./Ret." labels.  The rows written follow the block's header, here
  ;; on row 20: destination 21, times 23, passengers from 24.
  (let ((trips (vb::parse-schedule (shifted-two-block-day) :sheet-name "test-sheet")))
    (multiple-value-bind (out writes)
        (call-recording-writes
         (lambda ()
           (vb:book 20260409 "Detroit Airport" '("BW" "JC")
                    :dep-time "8:00 pm" :ret-time "9:00 pm"
                    :vehicle :dgh :trips trips))
         :sheet (shifted-two-block-day))
      (expect (search "Created DGH booking" out))
      (expect (equal '(("F21" (("Detroit Airport")) "test-sheet")
                       ("F23" (("8:00 pm")) "test-sheet")
                       ("G23" (("9:00 pm")) "test-sheet")
                       ("F24:F25" (("BW") ("JC")) "test-sheet")
                       ("G24:G25" (("BW") ("JC")) "test-sheet"))
                     writes))))

  ;; a-block-moved-since-the-snapshot-is-not-written
  ;; The snapshot has the second block on row 18; two rows inserted since
  ;; have put it on row 20.  The read before the write no longer finds a
  ;; block on row 18, so nothing is written by the stale row number.
  (let ((stale (vb::parse-schedule (two-block-day) :sheet-name "test-sheet")))
    (multiple-value-bind (out writes)
        (call-recording-writes
         (lambda ()
           (expect (not (vb:book 20260409 "Dentist" '("BW")
                                 :dep-time "11:00 am" :ret-time "1:00 pm"
                                 :vehicle :dgh :trips stale))))
         :sheet (shifted-two-block-day))
      (expect (search "is no longer on the test-sheet sheet" out))
      (expect (equal '() writes))))

  ;; passenger-already-out-is-refused
  ;; MM is on the DGH SHMS trip 8-11, so a second trip for MM at 9-10 in
  ;; another van is refused -- and BW, who is free, is not booked either.
  (let ((trips (vb::parse-schedule (two-block-day) :sheet-name "test-sheet")))
    (multiple-value-bind (out writes)
        (call-recording-writes
         (lambda ()
           (expect (not (vb:book 20260409 "Dentist" '("MM" "BW")
                                 :dep-time "9:00 am" :ret-time "10:00 am"
                                 :vehicle :lgh :trips trips))))
         :sheet (two-block-day))
      (expect (search "MM is already booked" out))
      (expect (search "nothing was booked" out))
      (expect (equal '() writes))))

  ;; passenger-free-once-their-trip-is-back
  (let ((trips (vb::parse-schedule (two-block-day) :sheet-name "test-sheet")))
    (multiple-value-bind (out writes)
        (call-recording-writes
         (lambda ()
           (vb:book 20260409 "Dentist" '("MM")
                    :dep-time "11:00 am" :ret-time "1:00 pm"
                    :vehicle :lgh :trips trips))
         :sheet (two-block-day))
      (expect (search "Created LGH booking" out))
      (expect (equal '("I4" "I6" "J6" "I7:I7" "J7:J7") (mapcar #'first writes)))))

  ;; a-slot-taken-since-the-snapshot-is-not-overwritten
  ;; The snapshot says every van is free; the sheet now has the DGH booked.
  ;; The read before the write catches it and nothing is written.
  (let ((stale (vb::parse-schedule (empty-sheet) :sheet-name "test-sheet")))
    (multiple-value-bind (out writes reads)
        (call-recording-writes
         (lambda ()
           (expect (not (vb:book 20260409 "Dentist" '("BW")
                                 :dep-time "9:00 am" :ret-time "10:00 am"
                                 :vehicle :dgh :trips stale))))
         :sheet (sheet-with-shms))
      (expect (search "while this request was being handled" out))
      (expect (equal '("test-sheet") reads))
      (expect (equal '() writes))))

  ;; a-passenger-added-since-the-snapshot-shifts-the-write
  ;; The snapshot has MM alone on the SHMS trip, so a write decided from it
  ;; would put GG in row 8, over DM.  The re-read puts GG in row 9.
  (let ((stale (vb::parse-schedule (sheet-with-shms) :sheet-name "test-sheet"))
        (now (make-test-sheet
              (make-block "Thursday April 9           Thursday April 9"
                          '(:dgh "SHMS") '(:dgh ("8:35 am" "10:30 am"))
                          '(:dgh (("MM" "DM") ("MM" "DM")))))))
    (multiple-value-bind (out writes)
        (call-recording-writes
         (lambda () (vb:book 20260409 "SHMS" '("GG") :trips stale))
         :sheet now)
      (expect (search "Added GG" out))
      (expect (equal '("F9:F9" "G9:G9") (mapcar #'first writes)))))

  ;; joining-refuses-someone-already-out-elsewhere
  ;; GG is on the LGH pool run 9-10, which overlaps the SHMS trip
  ;; 8:35-10:30, so GG is not added to it.
  (let* ((sheet (make-test-sheet
                 (make-block "Thursday April 9           Thursday April 9"
                             '(:dgh "SHMS" :lgh "Pool")
                             '(:dgh ("8:35 am" "10:30 am") :lgh ("9:00 am" "10:00 am"))
                             '(:dgh (("MM") ("MM")) :lgh (("GG") ("GG"))))))
         (trips (vb::parse-schedule sheet :sheet-name "test-sheet")))
    (multiple-value-bind (out writes)
        (call-recording-writes
         (lambda () (expect (not (vb:book 20260409 "SHMS" '("GG") :trips trips))))
         :sheet sheet)
      (expect (search "GG is already booked" out))
      (expect (equal '() writes))))

  ;; an-unreadable-time-blocks-rather-than-guesses
  ;; A booked trip whose own times cannot be read cannot be shown to be out
  ;; of the way, so the van it holds is not handed out again that day.
  (let* ((sheet (two-block-day :times '(:dgh ("" ""))))
         (trips (vb::parse-schedule sheet :sheet-name "test-sheet")))
    (multiple-value-bind (out writes)
        (call-recording-writes
         (lambda ()
           (expect (not (vb:book 20260409 "Dentist" '("BW")
                                 :dep-time "9:00 am" :ret-time "10:00 am"
                                 :vehicle :dgh :trips trips))))
         :sheet sheet)
      (expect (search "No vehicle is free" out))
      (expect (equal '() writes)))))

(defun fixture-header ()
  "Sheet header text for April 9."
  "Thursday April 9           Thursday April 9")

(defun run-book-natural (text sheet &key registered-initials)
  "Run BOOK-NATURAL on TEXT (and REGISTERED-INITIALS) with the sheet reads
returning SHEET, writes recorded and only one week configured.
Returns (values WRITES OUTPUT READS CONDITION): WRITES is a list of
(range values sheet-name), READS the number of sheet reads, CONDITION the
BOOKING-INCOMPLETE signalled, if any."
  (let ((writes '()) (reads 0) (condition nil) (out ""))
    (let ((vb::*weeks* '("Apr 6-12")))
      (with-mocked-functions ((vb::read-sheet (lambda (sheet-name)
                                                (declare (ignore sheet-name))
                                                (incf reads)
                                                sheet))
                              (vb::write-range (lambda (range values &key sheet-name)
                                                 (push (list range values sheet-name) writes))))
        (setf out (with-output-to-string (*standard-output*)
                    (handler-case (vb:book-natural
                                   text :registered-initials registered-initials)
                      (bn:booking-incomplete (c) (setf condition c)))))))
    (values (nreverse writes) out reads condition)))

(deftest book-natural-tests (:suite van-booking)
  ;; End-to-end through the parser and BOOK with the sheet mocked (see
  ;; RUN-BOOK-NATURAL), for April 9, the fixture sheets' day.
  ;; creates-a-new-booking
  (multiple-value-bind (writes out reads condition)
      (run-book-natural "Can BW and CG take the van to the dentist on April 9 from 8 am to 10 am?"
                        (make-test-sheet (make-block (fixture-header) '() '() '())))
    (expect (not condition))
    ;; the week sheet, then that same sheet again to verify before writing
    (expect (= 2 reads))
    (expect (search "Created DGH booking" out))
    (expect (equal '(("F4" (("dentist")) "Apr 6-12")
                     ("F6" (("8:00 am")) "Apr 6-12")
                     ("G6" (("10:00 am")) "Apr 6-12")
                     ("F7:F8" (("BW") ("CG")) "Apr 6-12")
                     ("G7:G8" (("BW") ("CG")) "Apr 6-12"))
                   writes)))

  ;; honours-vehicle-preference
  (multiple-value-bind (writes out)
      (run-book-natural "take the LGH to the dentist on April 9 for BW, 8 am to 10 am"
                        (make-test-sheet (make-block (fixture-header) '() '() '())))
    (expect (search "Created LGH booking" out))
    (expect (equal '("I4" "I6" "J6" "I7:I7" "J7:J7") (mapcar #'first writes))))

  ;; joins-an-existing-trip-without-times
  (multiple-value-bind (writes out)
      (run-book-natural "Please add GG to the SHMS trip on April 9"
                        (make-test-sheet
                         (make-block (fixture-header) '(:dgh "SHMS")
                                     '(:dgh ("8:35 am" "10:30 am"))
                                     '(:dgh (("MM") ("MM"))))))
    (expect (search "Added GG to DGH SHMS trip" out))
    (expect (equal '(("F8:F8" (("GG")) "Apr 6-12")
                     ("G8:G8" (("GG")) "Apr 6-12"))
                   writes)))

  ;; uses-the-sheets-destination-spelling
  ;; "saint marys church" in the message resolves to the sheet's
  ;; "Saint Mary's Church" and joins that trip instead of creating one.
  (multiple-value-bind (writes out)
      (run-book-natural "MM to saint marys church on April 9"
                        (make-test-sheet
                         (make-block (fixture-header) '(:lgh "Saint Mary's Church")
                                     '(:lgh ("5:00 pm" "8:00 pm"))
                                     '(:lgh (("MK") ("MK"))))))
    (expect (search "Added MM to LGH Saint Mary's Church trip" out))
    (expect (equal '("I8:I8" "J8:J8") (mapcar #'first writes))))

  ;; skips-passengers-already-on-the-trip
  (multiple-value-bind (writes out)
      (run-book-natural "add MM and GG to the SHMS trip on April 9"
                        (make-test-sheet
                         (make-block (fixture-header) '(:dgh "SHMS")
                                     '(:dgh ("8:35 am" "10:30 am"))
                                     '(:dgh (("MM") ("MM"))))))
    (expect (search "Skipped (already booked): MM" out))
    (expect (equal '(("F8:F8" (("GG")) "Apr 6-12")
                     ("G8:G8" (("GG")) "Apr 6-12"))
                   writes)))

  ;; missing-day-is-reported-before-any-sheet-read
  (multiple-value-bind (writes out reads condition)
      (run-book-natural "for the pool for MM 8 am to 10 am" (make-test-sheet))
    (declare (ignore out))
    (expect condition)
    (expect (= 0 reads))
    (expect (equal '() writes))
    (expect (equal '(:day) (bn:booking-incomplete-missing condition)))
    (expect (string= "pool" (getf (bn:booking-incomplete-understood condition) :destination)))
    (expect (string= "for the pool for MM 8 am to 10 am" (bn:booking-incomplete-text condition))))

  ;; missing-destination-and-passengers
  (multiple-value-bind (writes out reads condition)
      (run-book-natural "tomorrow at 8 am" (make-test-sheet))
    (declare (ignore writes out))
    (expect (= 0 reads))
    (expect (equal '(:destination :passengers) (bn:booking-incomplete-missing condition))))

  ;; lowercase-initials-on-the-sheet
  ;; BW and GG are on the sheet already (the SHMS trip), so "bw and gg" in
  ;; lowercase names them; the times do not overlap, so the LGH takes them.
  (multiple-value-bind (writes out reads condition)
      (run-book-natural "bw and gg to the pool on April 9 from 2 pm to 4 pm"
                        (make-test-sheet
                         (make-block (fixture-header) '(:dgh "SHMS")
                                     '(:dgh ("8:35 am" "10:30 am"))
                                     '(:dgh (("BW" "GG") ("BW" "GG"))))))
    (expect (not condition))
    (expect (search "Created LGH booking" out))
    (expect (= 2 reads))
    (expect (member '("I7:I8" (("BW") ("GG")) "Apr 6-12") writes :test #'equal)))

  ;; lowercase-initials-registered-with-the-bot
  ;; nobody but MM is on the sheet; BW is known from /iam
  (multiple-value-bind (writes out reads condition)
      (run-book-natural "add bw to the SHMS trip on April 9"
                        (make-test-sheet
                         (make-block (fixture-header) '(:dgh "SHMS")
                                     '(:dgh ("8:35 am" "10:30 am"))
                                     '(:dgh (("MM") ("MM")))))
                        :registered-initials '("BW"))
    (declare (ignore reads))
    (expect (not condition))
    (expect (search "Added BW to DGH SHMS trip" out))
    (expect (equal '(("F8:F8" (("BW")) "Apr 6-12")
                     ("G8:G8" (("BW")) "Apr 6-12"))
                   writes)))

  ;; lowercase-initials-in-the-report
  ;; the day is missing, but "bw" is on the sheet: the sheet is read once
  ;; so the report does not ask for passengers it was given
  (multiple-value-bind (writes out reads condition)
      (run-book-natural "bw to the pool at 2 pm to 4 pm"
                        (make-test-sheet
                         (make-block (fixture-header) '(:dgh "SHMS")
                                     '(:dgh ("8:35 am" "10:30 am"))
                                     '(:dgh (("BW") ("BW"))))))
    (declare (ignore out))
    (expect (= 1 reads))
    (expect (equal '() writes))
    (expect (equal '(:day) (bn:booking-incomplete-missing condition)))
    (expect (equal '("BW") (getf (bn:booking-incomplete-understood condition) :passengers))))

  ;; unknown-lowercase-initials-are-missing-passengers
  (multiple-value-bind (writes out reads condition)
      (run-book-natural "zz to the pool on April 9 at 2 pm to 4 pm"
                        (make-test-sheet
                         (make-block (fixture-header) '(:dgh "SHMS")
                                     '(:dgh ("8:35 am" "10:30 am"))
                                     '(:dgh (("BW") ("BW"))))))
    (declare (ignore out))
    (expect (= 1 reads))
    (expect (equal '() writes))
    (expect (equal '(:passengers) (bn:booking-incomplete-missing condition)))
    (expect (search "capitals for anyone new" (princ-to-string condition))))

  ;; no-trip-and-no-times-asks-for-times
  (multiple-value-bind (writes out reads condition)
      (run-book-natural "add BW to the pool trip on April 9"
                        (make-test-sheet (make-block (fixture-header) '() '() '())))
    (declare (ignore out))
    (expect condition)
    (expect (= 1 reads))
    (expect (equal '() writes))
    (expect (equal '(:dep-time :ret-time) (bn:booking-incomplete-missing condition)))
    (expect (search "No existing trip to pool" (bn:booking-incomplete-preamble condition)))
    (expect (string= "pool" (getf (bn:booking-incomplete-understood condition) :destination))))

  ;; only-return-time-missing
  (multiple-value-bind (writes out reads condition)
      (run-book-natural "BW to the pool on April 9 leaving at 8 am"
                        (make-test-sheet (make-block (fixture-header) '() '() '())))
    (declare (ignore writes out reads))
    (expect (equal '(:ret-time) (bn:booking-incomplete-missing condition)))
    (expect (string= "8:00 am" (getf (bn:booking-incomplete-understood condition) :dep-time))))

  ;; book-natural-calls-propose-booking
  ;; The parsed pieces reach PROPOSE-BOOKING in the sheet's formats, with
  ;; the pre-fetched trips passed through.
  (let ((book-args nil))
    (with-mocked-functions ((vb::fetch-all-trips (lambda (&key week) (declare (ignore week))
                                                   (list (make-trip :destination "Pool"
                                                                    :dep-passengers '("CG")))))
                            (vb:propose-booking
                             (lambda (date dest pax &key dep-time ret-time vehicle week trips)
                               (declare (ignore week))
                               (setf book-args (list :date date :dest dest :pax pax
                                                     :dep dep-time :ret ret-time
                                                     :vehicle vehicle :trips trips))
                               nil)))
      (vb:book-natural
       "I want to book the DGH for the pool next week Tuesday for cg and BW at seven PM to nine PM"
       :week "Apr 6-12")
      (expect (string= "Pool" (getf book-args :dest)))
      (expect (equal '("CG" "BW") (getf book-args :pax)))
      (expect-equal 20260414 (getf book-args :date))
      (expect (string= "7:00 pm" (getf book-args :dep)))
      (expect (string= "9:00 pm" (getf book-args :ret)))
      (expect (eq :dgh (getf book-args :vehicle)))
      (expect (= 1 (length (getf book-args :trips)))))))

(deftest proposal-tests (:suite van-booking)
  ;; PROPOSE-BOOKING decides what BOOK would write and writes nothing;
  ;; COMMIT-BOOKING writes it, after re-reading the sheet.  Fixtures as in
  ;; BOOK-TESTS: one block for "Thursday April 9" from sheet row 3.
  ;; a-new-booking-is-proposed-then-written
  (let ((trips (vb::parse-schedule (empty-sheet) :sheet-name "test-sheet"))
        (proposal nil))
    (multiple-value-bind (out writes reads)
        (call-recording-writes
         (lambda ()
           (setf proposal (vb:propose-booking 20260409 "Dentist" '("BW" "CG")
                                              :dep-time "8:00 am" :ret-time "10:00 am"
                                              :trips trips)))
         :sheet (empty-sheet))
      (expect (string= "" out))
      (expect (equal '() writes))
      (expect (equal '() reads)))
    (expect (eq :create (vb:proposal-action proposal)))
    (expect (vb:proposal-clash-checked-p proposal))
    ;; the list /view gives, not a table, and not struck through though the
    ;; trip is over (now is noon on the 10th)
    (let ((view (let ((bn:*now* (local-time:encode-timestamp 0 0 0 12 10 4 2026)))
                  (vb:proposal-trip-view proposal))))
      (expect (string= (format nil "*Thu Apr 9*~%• *8–10 am* · Dentist · DGH~%      *BW*, CG~%")
                       view)))
    ;; nothing is booked that day yet
    (expect (not (vb:proposal-day-view proposal)))
    ;; the write is BOOK's, after one re-read of the sheet
    (let ((written nil))
      (multiple-value-bind (out writes reads)
          (call-recording-writes (lambda () (setf written (vb:commit-booking proposal)))
                                 :sheet (empty-sheet))
        (expect written)
        (expect (search "Created DGH booking" out))
      (expect (equal '("test-sheet") reads))
      (expect (equal '(("F4" (("Dentist")) "test-sheet")
                       ("F6" (("8:00 am")) "test-sheet")
                       ("G6" (("10:00 am")) "test-sheet")
                         ("F7:F8" (("BW") ("CG")) "test-sheet")
                         ("G7:G8" (("BW") ("CG")) "test-sheet"))
                       writes)))))

  ;; a-join-is-proposed-with-the-passengers-added
  (let* ((trips (vb::parse-schedule (sheet-with-shms) :sheet-name "test-sheet"))
         (proposal (vb:propose-booking 20260409 "SHMS" '("GG") :trips trips)))
    (expect (eq :join (vb:proposal-action proposal)))
    (expect (equal '("MM" "GG") (trip-dep-passengers (vb:proposal-trip proposal))))
    (expect (equal '("MM" "GG") (trip-ret-passengers (vb:proposal-trip proposal))))
    ;; the day as booked now shows MM alone
    (let ((day (vb:proposal-day-view proposal)))
      (expect (search "SHMS" day))
      (expect (not (search "GG" day))))
    (multiple-value-bind (out writes)
        (call-recording-writes (lambda () (vb:commit-booking proposal))
                               :sheet (sheet-with-shms))
      (expect (search "Added GG to DGH SHMS trip" out))
      (expect (equal '(("F8:F8" (("GG")) "test-sheet")
                       ("G8:G8" (("GG")) "test-sheet"))
                     writes))))

  ;; the-day-as-booked-lists-that-day's-booked-trips-only
  (flet ((trip (vehicle destination departure)
           (make-trip :day "Thursday April 9" :date 20260409 :vehicle vehicle :destination destination
                      :departure departure :return-time ""
                      :dep-passengers '("MM") :ret-passengers '("MM"))))
    (let* ((dgh (trip :dgh "SHMS" "8:35 am"))
           (lgh (trip :lgh "Bank" "1 pm"))
           (free (make-trip :day "Thursday April 9" :date 20260409 :vehicle :chevy
                            :destination "" :departure "" :return-time ""))
           ;; another day's trip, and the free slot, are not listed
           (later (make-trip :day "Sunday April 19" :date 20260419 :vehicle :dgh :destination "Pool"
                             :departure "9 am" :return-time ""))
           (proposal (vb:make-proposal :action :create :date 20260409
                                       :trip (trip :chevy "Dentist" "11 am")
                                       :trips (list lgh free later dgh)))
           ;; noon the day before
           (bn:*now* (local-time:encode-timestamp 0 0 0 12 8 4 2026)))
      (expect (equal (list "*Tomorrow · Thu Apr 9*"
                           "• *8:35 am* · SHMS · DGH"
                           "      *MM*"
                           ""
                           "• *1 pm* · Bank · LGH"
                           "      *MM*")
                     (cl-ppcre:split "\\n" (vb:proposal-day-view proposal))))))

  ;; nobody-new-to-add-proposes-nothing
  (let ((trips (vb::parse-schedule (sheet-with-shms) :sheet-name "test-sheet")))
    (multiple-value-bind (out writes)
        (call-recording-writes
         (lambda () (expect (not (vb:propose-booking 20260409 "SHMS" '("MM") :trips trips)))))
      (expect (search "MM is already on the DGH trip to SHMS" out))
      (expect (equal '() writes))))

  ;; a-clash-proposes-nothing
  ;; GG is on the LGH pool run 9-10, which overlaps the SHMS trip: refused
  ;; before anyone is asked, as BOOK refuses it before writing.
  (let* ((sheet (make-test-sheet
                 (make-block "Thursday April 9           Thursday April 9"
                             '(:dgh "SHMS" :lgh "Pool")
                             '(:dgh ("8:35 am" "10:30 am") :lgh ("9:00 am" "10:00 am"))
                             '(:dgh (("MM") ("MM")) :lgh (("GG") ("GG"))))))
         (trips (vb::parse-schedule sheet :sheet-name "test-sheet")))
    (multiple-value-bind (out writes reads)
        (call-recording-writes
         (lambda () (expect (not (vb:propose-booking 20260409 "SHMS" '("GG") :trips trips))))
         :sheet sheet)
      (expect (search "GG is already booked" out))
      (expect (equal '() reads))
      (expect (equal '() writes))))

  ;; a-slot-taken-while-waiting-is-not-written-over
  ;; Proposed against an empty day; by the time of the yes, somebody else
  ;; has the DGH.
  (let* ((trips (vb::parse-schedule (empty-sheet) :sheet-name "test-sheet"))
         (proposal (vb:propose-booking 20260409 "Dentist" '("BW")
                                       :dep-time "11:00 am" :ret-time "12:00 pm"
                                       :trips trips)))
    (multiple-value-bind (out writes)
        (call-recording-writes (lambda () (expect (not (vb:commit-booking proposal))))
                               :sheet (sheet-with-shms))
      (expect (search "while this request was being handled" out))
      (expect (equal '() writes))))

  ;; the-15th-is-not-the-1st
  ;; Every van is taken on Sunday November 1; the 15th, on the tab two
  ;; weeks on, is free and has an SHMS trip.  A booking or a join for the
  ;; 1st must not land on the 15th.
  (let* ((bn:*now* (local-time:encode-timestamp 0 0 0 12 30 10 2026))
         (full (make-block "Sunday November 1           Sunday November 1"
                           '(:dgh "Mass" :lgh "Pool" :chevy "Shrine")
                           '(:dgh ("8:00 am" "9:00 am") :lgh ("8:00 am" "9:00 am")
                             :chevy ("8:00 am" "9:00 am"))
                           '(:dgh (("MM") ("MM")) :lgh (("DM") ("DM")) :chevy (("CG") ("CG")))))
         (later (make-block "Sunday November 15           Sunday November 15"
                            '(:dgh "SHMS") '(:dgh ("1:00 pm" "2:00 pm"))
                            '(:dgh (("BW") ("BW")))))
         (trips (append (vb::parse-schedule (make-test-sheet full) :sheet-name "Oct 26-Nov 1")
                        (vb::parse-schedule (make-test-sheet later) :sheet-name "Nov 9-15"))))
    (multiple-value-bind (out writes)
        (call-recording-writes
         (lambda ()
           (expect (not (vb:propose-booking 20261101 "Dentist" '("GG")
                                            :dep-time "10:00 am" :ret-time "11:00 am"
                                            :trips trips)))))
      (expect (search "No available vehicle slots for Sunday November 1" out))
      (expect (equal '() writes)))
    (expect-signals bn:booking-incomplete
                      (vb:propose-booking 20261101 "SHMS" '("GG") :trips trips)))

  ;; times-that-are-not-a-window-are-flagged
  (let* ((trips (vb::parse-schedule (empty-sheet) :sheet-name "test-sheet"))
         (proposal (vb:propose-booking 20260409 "Dentist" '("BW")
                                       :dep-time "7:00 pm" :ret-time "10:00 am"
                                       :trips trips)))
    (expect proposal)
    (expect (not (vb:proposal-clash-checked-p proposal))))

  ;; an-edit-is-proposed-afresh-and-writes-nothing
  (let ((vb::*weeks* '("Apr 6-12"))
        (sheet (make-test-sheet
                (make-block (fixture-header) '(:dgh "SHMS")
                            '(:dgh ("8:35 am" "10:30 am"))
                            '(:dgh (("MM") ("MM"))))))
        (proposal nil))
    (multiple-value-bind (out writes)
        (call-recording-writes
         (lambda ()
           (setf proposal (vb:propose-natural "BW to the dentist on April 9 from 11 am to noon")))
         :sheet sheet)
      (expect (string= "" out))
      (expect (equal '() writes)))
    ;; the DGH is out on the SHMS trip, so the LGH is the first van free
    (expect (eq :lgh (trip-vehicle (vb:proposal-trip proposal))))
    ;; the vehicle and the return change; the rest is kept
    (let ((revised nil) (changed nil))
      (multiple-value-bind (out writes reads)
          (call-recording-writes
           (lambda ()
             (multiple-value-setq (revised changed)
               (vb:revise-proposal proposal "take the Chevy, back at 1")))
           :sheet sheet)
        (expect (string= "" out))
        (expect (equal '("Apr 6-12") reads))
        (expect (equal '() writes)))
      (expect (equal '(:ret-time :vehicle) changed))
      (let ((trip (vb:proposal-trip revised)))
        (expect (eq :chevy (trip-vehicle trip)))
        (expect (string= "dentist" (trip-destination trip)))
        (expect (string= "11:00 am" (trip-departure trip)))
        (expect (string= "1:00 pm" (trip-return-time trip)))
        (expect (equal '("BW") (trip-dep-passengers trip)))))
    ;; naming the trip on the sheet turns it into a join, with BW added
    (let ((revised nil))
      (call-recording-writes
       (lambda () (setf revised (vb:revise-proposal proposal "the SHMS trip")))
       :sheet sheet)
      (expect (eq :join (vb:proposal-action revised)))
      (expect (equal '("MM" "BW") (trip-dep-passengers (vb:proposal-trip revised)))))
    ;; words that change nothing give nothing back
    (let ((result :unset))
      (call-recording-writes
       (lambda ()
         (setf result (multiple-value-list (vb:revise-proposal proposal "please"))))
       :sheet sheet)
      (expect (equal '(nil nil) result)))))

(defvar *gets* '()
  "The GETs the REPLY mock answered, most recent first: each its URL and
keyword arguments.")

(defun reply (json)
  "A mock for HTTP-REQUEST's GETs that answers JSON, a Lisp value, as the web
app would, and records the request in *GETS*."
  (lambda (url &rest args)
    (push (cons url args) *gets*)
    (com.inuoe.jzon:stringify json)))

(defun web-app (post &optional (get (reply (make-hash-table))))
  "A mock for HTTP-REQUEST that answers a POST with POST and any other
request with GET, both functions of the URL and the keyword arguments."
  (lambda (url &rest args &key method &allow-other-keys)
    (apply (if (eq method :post) post get) url args)))

(defun query-parameter (request name)
  "The parameter NAME of REQUEST, as *GETS* holds it."
  (cdr (assoc name (getf (rest request) :parameters) :test #'string=)))

(defun call-with-schedule-secret (secret thunk)
  "Call THUNK with the environment variable VAN_SCHEDULE_SECRET set to SECRET,
or, when SECRET is NIL, empty, which APPS-SCRIPT-SECRET takes as unset."
  (let ((saved (uiop:getenv "VAN_SCHEDULE_SECRET")))
    (unwind-protect
         (progn
           (setf (uiop:getenv "VAN_SCHEDULE_SECRET") (or secret ""))
           (funcall thunk))
      (setf (uiop:getenv "VAN_SCHEDULE_SECRET") (or saved "")))))

(deftest sheet-io-tests (:suite van-booking)
  ;; write-range-payload
  (let ((requests '()) (*gets* '()))
    (with-mocked-functions ((vb::apps-script-secret (constantly "test-secret"))
                            (http-request
                             (web-app
                              (lambda (uri &rest args)
                                (push (list* uri args) requests)
                                (values "" 302 '((:location . "https://example.invalid/result"))))
                              (reply (alexandria:plist-hash-table
                                      '("updatedCells" 1) :test #'equal)))))
      (expect (eql 1 (gethash "updatedCells"
                              (vb:write-range "F4" '(("SHMS")) :sheet-name "Apr 20-26"))))
      (expect (= 1 (length requests)))
      (expect (equal '("https://example.invalid/result") (mapcar #'first *gets*)))
      (destructuring-bind (uri &key method content content-type (redirect t)) (first requests)
        (expect (search "script.google.com" uri))
        (expect (search (format nil "spreadsheetId=~a" vb::*spreadsheet-id*) uri))
        (expect (eq :post method))
        (expect (not redirect))
        (expect (string= "application/json" content-type))
        (let* ((payload (com.inuoe.jzon:parse content))
               (arguments (gethash "arguments" payload))
               (body (gethash "body" payload)))
          (expect (string= "test-secret" (gethash "secret" payload)))
          (expect (string= "Apr 20-26!F4" (gethash "range" arguments)))
          (expect (string= "USER_ENTERED" (gethash "valueInputOption" arguments)))
          (expect (equalp #(#("SHMS")) (gethash "values" body))))))
    ;; without a sheet name the range is unqualified
    (with-mocked-functions ((vb::apps-script-secret (constantly "test-secret"))
                            (http-request
                             (web-app
                              (lambda (uri &rest args)
                                (declare (ignore uri))
                                (push args requests)
                                (values "" 302 '((:location . "https://example.invalid/r")))))))
      (vb:write-range "F7:F8" '(("BW") ("CG")))
      (let ((payload (com.inuoe.jzon:parse (getf (first requests) :content))))
        (expect (string= "F7:F8" (gethash "range" (gethash "arguments" payload))))
        (expect (equalp #(#("BW") #("CG")) (gethash "values" (gethash "body" payload)))))))

  ;; write-range-without-redirect-errors
  (with-mocked-functions ((vb::apps-script-secret (constantly "test-secret"))
                          (http-request
                           (web-app
                            (lambda (uri &rest args)
                              (declare (ignore uri args))
                              (values "" 200 '())))))
    (expect-signals error (vb:write-range "F4" '(("SHMS")) :sheet-name "Apr 20-26")))

  ;; write-range-needs-the-secret
  ;; The web app refuses a write without it, so none is sent.
  (let ((requests '()))
    (with-mocked-functions ((http-request
                             (lambda (uri &rest args)
                               (push (list* uri args) requests)
                               (values "" 200 '()))))
      (call-with-schedule-secret
       nil
       (lambda ()
         (expect-signals error (vb::apps-script-secret))
         (expect-signals error (vb:write-range "F4" '(("SHMS")) :sheet-name "Apr 20-26"))
         (expect (null requests))))
      (call-with-schedule-secret
       "from-the-environment"
       (lambda ()
         (expect (string= "from-the-environment" (vb::apps-script-secret)))))))

  ;; write-range-error-reply-errors
  ;; A write the script could not make, e.g. to a protected range, is an
  ;; error rather than a booking that silently did not happen.
  (let ((*gets* '()))
    (with-mocked-functions ((vb::apps-script-secret (constantly "test-secret"))
                            (http-request
                             (web-app
                              (lambda (uri &rest args)
                                (declare (ignore uri args))
                                (values "" 302 '((:location . "https://example.invalid/r"))))
                              (reply (alexandria:plist-hash-table
                                      '("error" "Exception: protected") :test #'equal)))))
      (expect-signals error (vb:write-range "F4" '(("SHMS")) :sheet-name "Apr 20-26"))))

  ;; read-sheet-asks-the-web-app
  (let ((*gets* '()))
    (with-mocked-functions ((http-request (reply #(#("a" "b") #("c" "d")))))
      (expect (equal '(("a" "b") ("c" "d")) (vb:read-sheet "Apr 20-26")))
      (expect (= 1 (length *gets*)))
      (expect (string= vb::*apps-script-url* (first (first *gets*))))
      (expect (string= "values" (query-parameter (first *gets*) "action")))
      (expect (string= "Apr 20-26" (query-parameter (first *gets*) "sheet")))
      (expect (string= vb::*spreadsheet-id* (query-parameter (first *gets*) "spreadsheetId")))))

  ;; read-sheet-keeps-sheet-rows
  ;; Row N of what READ-SHEET returns must be row N of the sheet, because
  ;; that is how PARSE-SCHEDULE knows where a block is.
  (let ((*gets* '())
        (rows #(#("title" "" "") #("" "" "")
                #("Monday April 20" "" "Chevy") #("" "two lines" "") #("" "" "Dep.")
                #("" "" "") #("" "" "") #("" "" "") #("" "" "")
                #("" "" "Chevy") #("" "" "") #("" "" "Dep.") #("" "" "") #("" "" ""))))
    (with-mocked-functions ((http-request (reply rows)))
      (let ((rows (vb:read-sheet "Apr 20-26")))
        (expect (= 14 (length rows)))
        (expect (equal '("Monday April 20" "" "Chevy") (third rows)))
        (expect (equal '("" "" "Chevy") (tenth rows)))
        (expect (equal '(3 10)
                       (remove-duplicates
                        (mapcar #'trip-block-start-row (vb::parse-schedule rows))))))))

  ;; read-sheet-error-reply-errors
  (let ((*gets* '()))
    (with-mocked-functions ((http-request (reply (alexandria:plist-hash-table
                                                  '("error" "Error: The spreadsheet has no tab named Nov 2-8")
                                                  :test #'equal))))
      (expect-signals error (vb:read-sheet "Nov 2-8")))))

(deftest sheet-discovery-tests (:suite van-booking)
  ;; The week tabs are discovered from the spreadsheet rather than
  ;; hardcoded, so /view keeps working as weeks are added.
  ;; sheet-tabs-asks-the-web-app
  (let ((*gets* '()))
    (with-mocked-functions ((http-request (reply #("Aug 31-Sep 6" "Sep 7-13" "St's / Dates" "Apr 13-19 "))))
      ;; every tab, in tab order, trailing space kept
      (expect (equal '("Aug 31-Sep 6" "Sep 7-13" "St's / Dates" "Apr 13-19 ")
                     (vb:sheet-tabs)))
      (expect (= 1 (length *gets*)))
      (expect (string= "tabs" (query-parameter (first *gets*) "action")))
      (expect (string= vb::*spreadsheet-id* (query-parameter (first *gets*) "spreadsheetId")))))

  ;; week-sheets-filters-caches-and-refreshes
  (let ((fetches 0)
        (vb::*weeks* nil)
        (vb::*week-sheets-cache* nil)
        (vb::*week-sheets-cache-seconds* 300))
    (with-mocked-functions ((vb:sheet-tabs
                             (lambda ()
                               (incf fetches)
                               (if (= fetches 1)
                                   '("Aug 31-Sep 6" "Fall 2026" "Sep 7-13"
                                     "Dates" "Blank Temp" "Week 1-2")
                                   '("Sep 14-20")))))
      ;; only week-shaped tab names survive, in tab order
      (expect (equal '("Aug 31-Sep 6" "Sep 7-13") (vb:week-sheets)))
      (expect (= 1 fetches))
      ;; a second call within the TTL reuses the cache
      (expect (equal '("Aug 31-Sep 6" "Sep 7-13") (vb:week-sheets)))
      (expect (= 1 fetches))
      ;; :refresh forces a new fetch
      (expect (equal '("Sep 14-20") (vb:week-sheets :refresh t)))
      (expect (= 2 fetches))
      ;; an expired cache is fetched again
      (let ((vb::*week-sheets-cache-seconds* 0))
        (expect (equal '("Sep 14-20") (vb:week-sheets)))
        (expect (= 3 fetches)))
      ;; a fixed *weeks* bypasses discovery entirely
      (let ((vb::*weeks* '("Apr 20-26")))
        (expect (equal '("Apr 20-26") (vb:week-sheets)))
        (expect (= 3 fetches)))))

  ;; lookups-use-discovered-weeks
  ;; The regression behind "No schedule sheets cover Friday September 4":
  ;; a week present in the spreadsheet but absent from any hardcoded list.
  (let ((vb::*weeks* nil)
        (vb::*week-sheets-cache* nil)
        (year (local-time:timestamp-year (bn:today))))
    (with-mocked-functions ((vb:sheet-tabs
                             (lambda () '("Aug 31-Sep 6" "Dates" "Sep 7-13"))))
      (expect (string= "Aug 31-Sep 6"
                       (vb::find-week-sheet (bn:parse-day (format nil "September 4 ~D" year)))))
      (expect (equal '("Aug 31-Sep 6" "Sep 7-13")
                     (vb::find-week-sheets-in-range (+ (* year 10000) 904) (+ (* year 10000) 908))))
      (expect (not (vb::find-week-sheet (bn:parse-day (format nil "December 25 ~D" year)))))
      ;; fetch-all-trips reads exactly the discovered week sheets
      (let ((reads '()))
        (with-mocked-functions ((vb:read-sheet (lambda (sheet-name)
                                                 (push sheet-name reads)
                                                 (make-test-sheet))))
          (vb:fetch-all-trips)
          (expect (equal '("Aug 31-Sep 6" "Sep 7-13") (reverse reads))))))))

(deftest driver-helpers (:suite van-booking)
  ;; departure-universal-time
  (let ((ut (vb::trip-departure-universal-time (make-trip :departure "8:35 am"))))
    (expect ut)
    (multiple-value-bind (s m h day month year) (decode-universal-time ut)
      (expect-equal '(0 35 8 8 4 2026) (list s m h day month year))))
  (multiple-value-bind (s m h) (decode-universal-time
                                (vb::trip-departure-universal-time (make-trip :departure "12:35 pm")))
    (declare (ignore s))
    (expect (= 35 m))
    (expect (= 12 h)))
  (expect (not (vb::trip-departure-universal-time (make-trip :departure ""))))
  (expect (not (vb::trip-departure-universal-time (make-trip :departure nil))))
  (expect (not (vb::trip-departure-universal-time (make-trip :departure "garbage"))))

  ;; a leg is timed on the day its block is read for
  ;; TODAYS-TRIPS reads TODAY's block, so its legs fall on TODAY, whatever
  ;; CL's clock says: on 2026-12-07 at 7:25 pm EST, when LOCAL-TIME's zone
  ;; was UTC's, Tuesday's 7:55 pm return was timed on Monday and reminded.
  (let* ((bn:*now* (local-time:timestamp+ (local-time:now) 3 :day))
         (leaves (local-time:universal-to-timestamp
                  (vb::today-universal-time "7:55 pm"))))
    (expect (= (local-time:timestamp-day bn:*now*) (local-time:timestamp-day leaves)))
    (expect (= 19 (local-time:timestamp-hour leaves)))
    (expect (= 55 (local-time:timestamp-minute leaves))))

  ;; passenger-trips-today
  (let* ((day-str (bn:format-booking-day (bn:today)))
         (sheet (make-test-sheet
                 (make-block (format nil "~a           ~a" day-str day-str)
                             '(:dgh "SHMS" :lgh "Shrine")
                             '(:dgh ("8:00 am" "10:00 am") :lgh ("5:00 pm" "8:00 pm"))
                             '(:dgh (("BW" "CG") ("BW" "CG")) :lgh (("CG") ("CG")))))))
    (call-with-mock-read-sheet
     sheet
     (lambda ()
       ;; a week range covering every day of the year
       (let ((vb::*weeks* '("Jan 1-Dec 31")))
         (let ((trips (vb::trips-for-passenger-today "BW")))
           (expect (= 1 (length trips)))
           (expect (string= "SHMS" (trip-destination (first trips)))))
         ;; CG drives the LGH trip and rides on the DGH one: both count
         (let ((trips (vb::trips-for-passenger-today "cg")))
           (expect (equal '("SHMS" "Shrine")
                          (sort (mapcar #'trip-destination trips) #'string<))))
         (expect (equal '() (vb::trips-for-passenger-today "ZZ"))))
       ;; no sheet covers today
       (let ((vb::*weeks* '("Feb 30-Feb 31")))
         (expect (equal '() (vb::trips-for-passenger-today "BW")))))))

  ;; return-passenger-trips-today
  ;; The return leg has its own passengers: DM drives the DGH home although
  ;; BW drove it out, and CG only comes back.  Everyone on the return
  ;; counts, driving or riding -- BW, riding home, was missed on 2026-11-18
  ;; when only the return's driver was looked up.
  (let* ((day-str (bn:format-booking-day (bn:today)))
         (sheet (make-test-sheet
                 (make-block (format nil "~a           ~a" day-str day-str)
                             '(:dgh "SHMS")
                             '(:dgh ("8:35 am" "12 pm"))
                             '(:dgh (("BW" "DM") ("DM" "BW" "CG")))))))
    (call-with-mock-read-sheet
     sheet
     (lambda ()
       (let ((vb::*weeks* '("Jan 1-Dec 31")))
         (dolist (initial '("dm" "BW" "CG"))
           (let ((trips (vb::trips-for-return-passenger-today initial)))
             (expect (= 1 (length trips)) initial)
             (expect (string= "SHMS" (trip-destination (first trips))))))
         (expect (equal '() (vb::trips-for-return-passenger-today "ZZ")))
         ;; CG only comes back, so has no departure to be reminded of
         (expect (equal '() (vb::trips-for-passenger-today "CG")))
         ;; trips already read are filtered as they are, without a read
         (let ((trips (vb::todays-trips)))
           (with-mocked-functions ((vb:read-sheet
                                    (lambda (sheet-name)
                                      (error "read ~a again" sheet-name))))
             (expect (= 1 (length (vb::trips-for-passenger-today "BW" trips))))
             (expect (= 1 (length (vb::trips-for-return-passenger-today "CG" trips))))
             (expect (equal '() (vb::trips-for-return-passenger-today "BW" '())))))))))

  ;; return-universal-time
  (multiple-value-bind (s m h) (decode-universal-time
                                (vb::trip-return-universal-time (make-trip :return-time "12 pm")))
    (expect (= 0 s))
    (expect (= 0 m))
    (expect (= 12 h)))
  ;; a cell marked by hand is still read: CG drove this return on
  ;; 2026-11-18 and was not reminded of it
  (multiple-value-bind (s m h) (decode-universal-time
                                (vb::trip-return-universal-time (make-trip :return-time "*12:30 pm")))
    (expect (= 0 s))
    (expect (= 30 m))
    (expect (= 12 h)))
  (expect (not (vb::trip-return-universal-time (make-trip :return-time ""))))
  (expect (not (vb::trip-return-universal-time (make-trip :departure "8:35 am"))))

  ;; sheet-clock
  (loop for (cell minutes) in '(("8:35 am" 515) ("12 pm" 720) ("4:55" 1015)
                                ("*12:30 pm" 750) ("12:30 pm*" 750) ("~4:55pm" 1015)
                                ("**9:35 AM**" 575) ("8:35 am - 9 am" 515)
                                ("approx. 9am" 540) ("noon" 720)
                                ;; the 24-hour clock without a colon, which
                                ;; left the CHEVY's legs unreminded (Nov 30, Dec 7)
                                ("1730" 1050) ("1725" 1045) ("*1730" 1050)
                                ("1730*" 1050) ("approx. 0830" 510) ("17:30" 1050))
        do (expect (eql minutes (vb::sheet-clock cell)) cell))
  ;; no time of day in the cell, or only a bare number of up to three digits
  (dolist (cell '(nil "" "TBD" "after class" "2 cars" "*" "830" "83p" "17305"))
    (expect (not (vb::sheet-clock cell)) (prin1-to-string cell)))
  ;; a trip's window reads its marked cells too
  (expect (equal '(515 750)
                 (multiple-value-list
                  (vb::trip-window (make-trip :departure "8:35 am" :return-time "*12:30 pm")))))

  ;; a return without am or pm is read after its departure
  ;; The CHEVY's "83p" to "1130" of Nov 28: back at 11:30 pm, not 11:30 am.
  ;; A return is put in the evening only when the morning would bring it
  ;; back at or before it leaves and the evening after.
  (loop for (dep ret minutes) in '(("8:30 pm" "1130" 1410) ("8:30 pm" "11:30" 1410)
                                   ("4:55" "9:30" 1290) ("10 am" "10" 1320)
                                   ("10 am" "11:30" 690) ("8:30 pm" "11:30 am" 690)
                                   ("8:30 pm" "0130" 90) ("11 pm" "9:00" 540)
                                   ("8:30 pm" "12:30" 750) ("TBD" "9:30" 570)
                                   ("8:30 pm" "*11:30" 1410))
        do (expect (eql minutes (vb::sheet-clock ret dep))
                   (format nil "~s back from ~s reads as ~a" ret dep minutes)))
  ;; the clash window and the return's reminder read it so
  (let ((trip (make-trip :departure "8:30 pm" :return-time "1130")))
    (expect (equal '(1230 1410) (multiple-value-list (vb::trip-window trip))))
    (let ((leaves (local-time:universal-to-timestamp
                   (vb::trip-return-universal-time trip))))
      (expect (= 23 (local-time:timestamp-hour leaves)))
      (expect (= 30 (local-time:timestamp-minute leaves)))))

  ;; remind-departure-wording
  (expect (string= "BW is the driver of the DGH for a trip to SHMS departing at 8:35 am and DM, CG are passengers."
                   (vb:remind-departure (make-trip :vehicle :dgh :destination "SHMS"
                                                   :departure "8:35 am"
                                                   :dep-passengers '("BW" "DM" "CG")))))
  (expect (string= "BW is the driver of a personal vehicle for a trip to SHMS departing at 8:35 am and DM is a passenger."
                   (vb:remind-departure (make-trip :vehicle :personal :destination "SHMS"
                                                   :departure "8:35 am"
                                                   :dep-passengers '("BW" "DM")))))
  (expect (string= "BW is the driver for a trip to SHMS departing at 8:35 am with no other passengers."
                   (vb:remind-departure (make-trip :destination "SHMS" :departure "8:35 am"
                                                   :dep-passengers '("BW")))))

  ;; remind-return-wording
  (expect (string= "BW is the driver for the return from SHMS at 12 pm with no other passengers."
                   (vb:remind-return (make-trip :destination "SHMS" :return-time "12 pm"
                                                :ret-passengers '("BW")))))
  (expect (string= "BW is the driver for the return from SHMS at 12 pm and DM is a passenger."
                   (vb:remind-return (make-trip :destination "SHMS" :return-time "12 pm"
                                                :ret-passengers '("BW" "DM")))))
  (expect (string= "BW is the driver for the return from SHMS at 12 pm and DM, CG are passengers."
                   (vb:remind-return (make-trip :destination "SHMS" :return-time "12 pm"
                                                :ret-passengers '("BW" "DM" "CG")))))
  ;; a trip that knows its vehicle names it
  (expect (string= "BW is the driver of the LGH for the return from SHMS at 12 pm and DM is a passenger."
                   (vb:remind-return (make-trip :vehicle :lgh :destination "SHMS"
                                                :return-time "12 pm"
                                                :ret-passengers '("BW" "DM")))))

  ;; remind-change-wording
  (flet ((departure (&rest passengers)
           (make-trip :vehicle :dgh :destination "SHMS" :departure "8:35 am"
                      :dep-passengers passengers))
         (return-leg (&rest passengers)
           (make-trip :vehicle :lgh :destination "SHMS" :return-time "12 pm"
                      :ret-passengers passengers)))
    ;; the same people with the same driver: no alert, whatever the order
    ;; after the driver or the case of the initials
    (expect (not (vb:remind-change (departure "BW" "DM" "CG") (departure "BW" "DM" "CG") :departure)))
    (expect (not (vb:remind-change (departure "BW" "DM" "CG") (departure "bw" "CG" "dm") :departure)))
    ;; the departure's passengers are compared, not the return's
    (expect (not (vb:remind-change (departure "BW") (make-trip :dep-passengers '("BW")
                                                              :ret-passengers '("DM"))
                                   :departure)))
    ;; added and removed, then the leg as it reads now
    (expect (string= "Passengers changed since your reminder: GG added; DM removed. BW is the driver of the DGH for a trip to SHMS departing at 8:35 am and CG, GG are passengers."
                     (vb:remind-change (departure "BW" "DM" "CG") (departure "BW" "CG" "GG")
                                       :departure)))
    (expect (string= "Passengers changed since your reminder: GG, JC added. BW is the driver of the DGH for a trip to SHMS departing at 8:35 am and GG, JC are passengers."
                     (vb:remind-change (departure "BW") (departure "BW" "GG" "JC") :departure)))
    ;; the same people with another driver
    (expect (string= "Passengers changed since your reminder: DM drives instead of BW. DM is the driver of the LGH for the return from SHMS at 12 pm and BW is a passenger."
                     (vb:remind-change (return-leg "BW" "DM") (return-leg "DM" "BW") :return)))
    ;; the driver taken off
    (expect (string= "Passengers changed since your reminder: BW removed; DM drives instead of BW. DM is the driver of the LGH for the return from SHMS at 12 pm with no other passengers."
                     (vb:remind-change (return-leg "BW" "DM") (return-leg "DM") :return)))
    ;; nobody left: the leg as it was reminded, whatever is left of its cells
    (expect (string= "Passengers changed since your reminder: BW, DM removed. Nobody is on the trip in the DGH to SHMS departing at 8:35 am now."
                     (vb:remind-change (departure "BW" "DM") (make-trip :vehicle :dgh) :departure)))
    (expect (string= "Passengers changed since your reminder: BW removed. Nobody is on the return in the LGH from SHMS at 12 pm now."
                     (vb:remind-change (return-leg "BW") (make-trip :vehicle :lgh) :return))))

  ;; vehicle-phrase-wording
  (expect (string= "the DGH" (vb::vehicle-phrase :dgh)))
  (expect (string= "the LGH" (vb::vehicle-phrase :lgh)))
  (expect (string= "the Chevy" (vb::vehicle-phrase :chevy)))
  (expect (string= "a personal vehicle" (vb::vehicle-phrase :personal)))
  (expect (not (vb::vehicle-phrase nil))))

;;; --- Properties ---

(defexperiment the-bots-times-are-read-back
    (:suite van-booking
     :factors ((hour from 0 to 23))
     :claim "every minute of the day, written as the bot writes a time, is read back from the sheet as that minute")
  (expect (null (loop for minute below 60
                      unless (eql (+ (* 60 hour) minute)
                                  (vb::sheet-clock (bn:format-time-12h hour minute)))
                        collect (bn:format-time-12h hour minute)))
          "no time read as another"))
