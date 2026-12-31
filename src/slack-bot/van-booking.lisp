;;;; SPDX-FileCopyrightText: 2026  Ben H. W.<foss@bhw.name>
;;;; SPDX-License-Identifier: AGPL-3.0-or-later

(uiop:define-package #:bhw/slack-bot/van-booking
  (:use #:common-lisp)
  (:import-from #:alexandria)
  (:import-from #:cl-ppcre)
  (:import-from #:com.inuoe.jzon)
  (:import-from #:local-time)
  (:import-from #:bhw/http #:http-request)
  (:import-from #:bhw/slack-bot/booking-nlp
                #:parse-booking #:revise-booking #:possible-initials
                #:booking-request-destination #:booking-request-day-datetime
                #:booking-request-passengers #:booking-request-dep-time
                #:booking-request-ret-time #:booking-request-vehicle
                #:booking-request-missing #:booking-request-understood
                #:booking-incomplete
                #:*now* #:today #:monday-index #:parse-day #:nearest-dates #:parse-clock #:month-number
                #:weekday-index #:format-time-12h #:format-booking-day #:*month-names*)
  (:local-nicknames (#:acl2 #:bhw/acl2))
  (:export
   ;; struct
   #:trip #:make-trip #:copy-trip #:trip-p
   #:trip-day #:trip-date #:trip-vehicle #:trip-destination #:trip-departure
   #:trip-return-time #:trip-dep-passengers #:trip-ret-passengers
   #:trip-block-start-row #:trip-dep-col #:trip-ret-col #:trip-sheet-name
   ;; public API
   #:parse-schedule #:find-trips #:find-empty-slot
   #:add-passengers #:create-booking #:book #:print-trip
   #:read-sheet #:write-range
   #:fetch-all-trips #:known-destinations
   #:sheet-tabs #:week-sheets
   #:book-natural
   ;; proposals: a booking decided, shown, then written
   #:proposal #:make-proposal #:proposal-p
   #:proposal-action #:proposal-date #:proposal-day #:proposal-trip #:proposal-trips
   #:proposal-passengers
   #:proposal-request
   #:propose-booking #:propose-natural #:revise-proposal #:commit-booking
   #:proposal-day-view #:proposal-trip-view #:proposal-clash-checked-p
   #:remind-driver
   #:remind-departure
   #:view-schedule
   #:date-range-phrase-p
   #:trips-for-passenger-today
   #:trip-departure-universal-time
   #:remind-return
   #:remind-change
   #:todays-trips
   #:trips-for-return-passenger-today
   #:trip-return-universal-time)
  (:documentation
   "
  - parse-schedule — reads the full sheet and extracts its trip structs with
  their sheet row numbers
  - find-trips — filters by date and/or destination (substring, case-insensitive)
  - dates are DATE-KEYs, integers such as 20260420, wherever trips are looked
  up, compared or booked: PARSE-SCHEDULE gives each trip its own, the year
  taken from its tab's range, and a day's name is made from one only to be read
  (DAY-NAME)
  - sheet-tabs / week-sheets — list the spreadsheet's tabs and the subset whose
  names are week ranges such as \"Aug 31-Sep 6\"; the week list is cached
  briefly and can be pinned by binding *weeks*
  - read-sheet / write-range — the spreadsheet itself, through the Apps Script
  web app in van-booking.gs: the only way this code touches it
  - fetch-all-trips — reads and parses every week sheet (or one week)
  - book — top-level entry point:
    - Existing trip found → adds passengers to both dep and ret columns
    - No match + times provided → creates new booking with vehicle priority DGH → LGH →
  Chevy
    - No match + no times → signals BOOKING-INCOMPLETE naming the absent time(s)
    - No week sheet covers the day → informs user (before asking for times)
    - No empty slots → informs user
    - Conflicts → informs user and writes nothing (see below)
  - conflict checks, run by BOOK before every write and again on a fresh read
  of the sheet immediately before the first cell is written:
    - the van is already out that day over an overlapping window — passed over
  when the vehicle was chosen automatically, refused when it was named
    - a passenger is already on an overlapping trip that day, in any vehicle
    - the slot was booked by somebody else since the schedule was read
  Times are half-open, so a van due back at 11:00 can go out again at 11:00,
  and a booked trip whose own times cannot be read blocks unconditionally;
  the windows and their clashes are bhw/acl2's, which formal/ proves things of
  - book-natural — free-form English frontend to book (see bhw/slack-bot/booking-nlp).
    Signals BOOKING-INCOMPLETE, whose report asks the user to re-send the request
    with the missing pieces, when destination, day or passengers cannot be found.
  - propose-booking / propose-natural — book and book-natural up to the write:
    they return a PROPOSAL, shown with proposal-day-view (the day as booked
    now) and proposal-trip-view (the trip as it will read), which
    commit-booking writes after re-reading the sheet and checking again;
    revise-proposal applies an edit (\"8 to 10 pm\", \"take the LGH\")
  - view-schedule — list the booked trips of a natural-language date range, day by day"))

(in-package #:bhw/slack-bot/van-booking)

(defparameter *spreadsheet-id* "1qxx5mDsrqAqGBrwLeSs0V6R_70FSNm1-ruFWxvHVgu8")

(defparameter *weeks* nil
  "Optional fixed list of week sheet names.  NIL, the default, means
WEEK-SHEETS discovers the current week tabs from the spreadsheet itself, so
the code keeps working as new weeks are added.  Bind or set this to a fixed
list (e.g. '(\"Apr 20-26\")) to bypass discovery; the tests do that.")

(defparameter *week-sheets-cache-seconds* 300
  "How long, in seconds, a discovered week-sheet list is reused by WEEK-SHEETS
before the spreadsheet's tab list is fetched again.")

(defvar *week-sheets-cache* nil
  "(fetched-universal-time . week-sheets) from the last discovery, or NIL.")

(defparameter *apps-script-url*
  "https://script.google.com/macros/s/AKfycbyR4Ffk5mjAUPUXOwQLIfjBiviyvm2rnNLpbBQvXAfTBNdAgEfR5KfE-45pPd2eTSz98g/exec"
  "The web app deployment of van-booking.gs, which reads and writes the
spreadsheet on this code's behalf.")

(defparameter *vehicles*
  '((:dgh      5 6)
    (:lgh      8 9)
    (:chevy    2 3)
    (:personal 11 12))
  "Vehicle specs: (keyword dep-col ret-col). Order = booking priority (Personal excluded from auto).")

(defparameter *auto-vehicles* '(:dgh :lgh :chevy)
  "Vehicle priority order for automatic assignment.")

(defstruct trip
  ;; The day as the sheet labels it ("Monday April 20"), to be shown, and as
  ;; a DATE-KEY, by which trips are found and ordered: NIL when the label is
  ;; no date or contradicts itself (LABEL-KEY), and then no day finds the trip.
  day
  date
  vehicle
  destination
  departure
  return-time
  dep-passengers
  ret-passengers
  block-start-row
  dep-col
  ret-col
  sheet-name
  ;; Where PARSE-SCHEDULE found the passengers of each column, in rows
  ;; counted from the block's header row: the row of each of DEP-PASSENGERS
  ;; and RET-PASSENGERS (a cleared cell leaves a gap, so they need not follow
  ;; one another), and the blank rows of the column's passenger rows, where
  ;; more can be written (WRITE-PASSENGERS).
  dep-passenger-rows
  ret-passenger-rows
  dep-open-rows
  ret-open-rows)

(defun vehicle-cols (vehicle)
  "Return (dep-col ret-col) for VEHICLE keyword."
  (let ((spec (assoc vehicle *vehicles*)))
    (unless spec (error "Unknown vehicle: ~a" vehicle))
    (values (second spec) (third spec))))

(defun col-letter (idx)
  "Convert 0-indexed column number to spreadsheet letter (0=A, 2=C, etc.)."
  (string (code-char (+ (char-code #\A) idx))))

(defun non-blank-p (s)
  "Return T if S is a non-empty, non-blank string."
  (and (stringp s) (plusp (length (trim-cell s)))))

(defun safe-nth (n list)
  "Like NTH but returns \"\" if out of bounds."
  (or (nth n list) ""))

(defun trim-cell (cell)
  "CELL without the spaces and tabs around its text."
  (string-trim '(#\Space #\Tab) cell))

(defun row-cell (row col)
  "The trimmed text of ROW's cell in column COL (0-indexed), \"\" when ROW
is that short."
  (trim-cell (safe-nth col row)))

(defparameter *day-label-regex*
  "^([A-Za-z]+)\\s+([A-Za-z]+)\\s+(\\d{1,2})(?!\\d)"
  "Regex matching a day as the sheet labels it, by its shape: weekday, month
and day of the month.")

(defun extract-day-from-header (row)
  "Extract day string from the merged header row (col A has repeated day text).
   Returns e.g. \"Monday March 30\" or NIL.  The label is read by its shape,
   weekday, month and day, and given back with single spaces: the copies of
   it in the cell are separated by runs of spaces, but a label typed by hand
   can hold a double space too (\"Monday November  16\" on 2026-11-16), and
   cutting at the first double space made that day \"Monday November\", which
   no day matched, so its trips were neither reminded nor found.  A cell of
   another shape is cut at its first double space, as before."
  (let ((cell (row-cell row 0)))
    (when (non-blank-p cell)
      (or (cl-ppcre:register-groups-bind (weekday month day)
              (*day-label-regex* cell)
            (format nil "~a ~a ~a" weekday month day))
          (let ((pos (search "  " cell)))
            (if pos (subseq cell 0 pos) cell))))))

(defun header-cell-p (cell)
  "Return T if CELL looks like a block header rather than a passenger initial."
  (member cell '("Chevy" "DGH" "LGH" "Personal" "Dep." "Ret." "MONDAY" "Tuesday"
                 "Wednesday" "Thursday" "Friday" "Saturday" "Sunday")
          :test #'string-equal))

(defun label-row-p (row)
  "Return T if ROW carries no booking data: every cell from column C on is
blank or a block label (see HEADER-CELL-P).  That covers the
\"Chevy/DGH/LGH/Personal\" and \"Dep./Ret.\" header rows and the weekday
reminder the sheet keeps in the Personal column (e.g. \"Saturday\" in L) on
the last row of each block.  Columns A and B are ignored because the merged
day text lives in A on header rows.

PARSE-SCHEDULE uses this to decide whether the row at the time offset really
holds times: in a read that has lost the block's empty rows (the gviz CSV
dropped them), the row found there for a block with no times is that weekday
reminder, and reading it as data made every unbooked block look like a
Personal trip departing at \"Saturday\"."
  (every (lambda (cell)
           (let ((c (trim-cell cell)))
             (or (not (non-blank-p c)) (header-cell-p c))))
         (nthcdr 2 row)))

(defun block-header-row-p (row)
  "True when ROW is the header row a block starts on: \"Chevy\" in column C."
  (string-equal (row-cell row 2) "Chevy"))

(defun note-cell-p (cell)
  "True when CELL, written among a block's passengers, is a note rather than
somebody's initials: it holds a word of four letters or more, as
\"unavailable\" does, written under a blank cell of an LGH column in the
\"Nov 30-Dec 6\" tab.  Initials are two or three letters wherever the bot takes them
(`/subscribe`, KNOWN-INITIALS), so no subscriber is lost to this; \"C&S\" and
\"?\", which the sheet writes in passengers' places, are not notes."
  (cl-ppcre:scan "[A-Za-z]{4,}" cell))

(defun collect-passengers (rows start-offset col max-rows)
  "The passengers written in column COL of ROWS from row START-OFFSET on,
with, as second and third values, the rows of ROWS they are on and the blank
rows among the rows scanned, where more can be written.  A blank cell is
passed over: taking someone off a trip by clearing their cell leaves a gap,
and stopping there lost everyone below it, who then had no reminder.  A note
(NOTE-CELL-P) is passed over too, and is no room for anyone.  The scan ends
at a block label in COL (HEADER-CELL-P: the next block's labels, or the
weekday reminder the sheet keeps under the passengers), at the next block's
header row, or after MAX-ROWS rows, which keeps it out of whatever is written
under the last block of a tab."
  (loop for row in (nthcdr start-offset rows)
        for i from start-offset below (+ start-offset max-rows)
        for cell = (row-cell row col)
        until (or (block-header-row-p row) (header-cell-p cell))
        when (not (non-blank-p cell))
          collect i into open
        when (and (non-blank-p cell) (not (note-cell-p cell)))
          collect cell into passengers
          and collect i into indexes
        finally (return (values passengers indexes open))))

(defun filter-new-passengers (passengers existing)
  "Return elements of PASSENGERS not already in EXISTING (string-equal comparison)."
  (remove-if (lambda (p) (member p existing :test #'string-equal)) passengers))

(defun trip-passengers (trip)
  "Everyone written on TRIP, out or back; someone on both legs is listed twice."
  (append (trip-dep-passengers trip) (trip-ret-passengers trip)))

(defun make-date-key (year month day)
  "The YYYYMMDD integer of YEAR, MONTH and DAY, which orders as the dates do."
  (+ (* year 10000) (* month 100) day))

(defun date-key (dt)
  "Return YYYYMMDD integer for the LOCAL-TIME timestamp DT, suitable for ordering."
  (make-date-key (local-time:timestamp-year dt)
                 (local-time:timestamp-month dt)
                 (local-time:timestamp-day dt)))

(defun key-date (key)
  "The day of KEY, a DATE-KEY, as a LOCAL-TIME timestamp: midnight at its start."
  (multiple-value-bind (year month-day) (floor key 10000)
    (multiple-value-bind (month day) (floor month-day 100)
      (local-time:encode-timestamp 0 0 0 0 day month year))))

(defun day-name (key)
  "The day of KEY, a DATE-KEY, as the sheet and the bot write it: \"Monday
April 20\"."
  (format-booking-day (key-date key)))

(defun parse-week-range (sheet-name)
  "Parse SHEET-NAME like \"Apr 20-26\" or \"Mar 30-Apr 5 (Holy wk)\".
Returns (values start-key end-key), DATE-KEYs, or (values nil nil) if the
name does not match the expected shape (including names whose month word is
not a month, e.g. \"Week 1-2\").  The name has no year: the week is the one
nearest today (NEAREST-DATES), and one that ends in an earlier month than it
starts in, \"Dec 28-Jan 3\", ends in the next year.  A day past the end of
its month (\"Nov 24-31\") is read as the month's last."
  (cl-ppcre:register-groups-bind (sm (#'parse-integer sd) em (#'parse-integer ed))
      ("^([A-Za-z]+)\\s+(\\d+)\\s*-\\s*(?:([A-Za-z]+)\\s+)?(\\d+)" sheet-name)
    (let* ((start-month (month-number sm))
           (end-month (if em (month-number em) start-month)))
      (when (and start-month end-month (plusp sd) (plusp ed))
        (flet ((date (year month day)
                 (local-time:encode-timestamp
                  0 0 0 0 (min day (local-time:days-in-month month year)) month year)))
          (multiple-value-bind (start end)
              (nearest-dates (lambda (year)
                               (values (date year start-month sd)
                                       (date (if (< end-month start-month) (1+ year) year)
                                             end-month ed))))
            (values (date-key start) (date-key end))))))))

(defun label-key (label &optional start-key end-key)
  "The DATE-KEY of LABEL, a day as the sheet labels it (\"Monday April 20\"),
or NIL when it is no such day.  START-KEY and END-KEY are the range of its tab
(PARSE-WEEK-RANGE), which gives the label its year: the range's last for a day
in the range's last month, else its first.  Without them the year is the one
that puts it nearest today.

A label whose weekday is not its date's is NIL too.  It was mistyped, or its
tab is of another year, and it cannot be told which day its block is for:
booking into it, or reminding by it, could be a day out."
  (cl-ppcre:register-groups-bind (weekday month) (*day-label-regex* label)
    (let* ((month (month-number month))
           (date (and month
                      (parse-day label
                                 :year (cond ((null start-key) nil)
                                             ((= month (mod (floor end-key 100) 100))
                                              (floor end-key 10000))
                                             (t (floor start-key 10000)))))))
      (when (and date
                 (eql (weekday-index weekday) (monday-index date)))
        (date-key date)))))

(defun parse-schedule (rows &key sheet-name)
  "Parse spreadsheet ROWS into a list of TRIP structs.
   SHEET-NAME is stored on each trip for write-back, and its range, when it
   names a week, gives each trip's date its year (LABEL-KEY).
   A block's start row is the sheet row its header (\"Chevy\" in column C) was
   found on, so ROWS must be the whole tab with its empty rows in place,
   which is what READ-SHEET returns.  Blocks are not assumed to sit a fixed
   number of rows apart: a row inserted by hand into one block moves every
   block below it, and a booking placed by counting blocks then landed that
   many rows too high, over the \"Dep./Ret.\" labels."
  (let ((trips '())
        (current-day nil)
        (current-date nil)
        (week (and sheet-name (multiple-value-list (parse-week-range sheet-name)))))
    (loop for row in rows
          for i from 0
          when (block-header-row-p row)
            do (let ((day (extract-day-from-header row)))
                 ;; A header without a label carries the previous block's day.
                 (when day
                   (setf current-day day
                         current-date (apply #'label-key day week))))
               ;; The row after the header is the destination row, unless
               ;; that row is missing and "Dep./Ret." follows directly.
               (let* ((next-row (nth (1+ i) rows))
                      (dest-row (and next-row
                                     (not (string-equal "Dep." (row-cell next-row 2)))
                                     next-row))
                      (time-offset (if dest-row 3 2))
                      (pass-offset (1+ time-offset)))
                 (when (and current-day (< (+ i time-offset) (length rows)))
                   (let* ((time-row (nth (+ i time-offset) rows))
                          ;; With no times the row is blank, or, in a read
                          ;; that has lost the block's empty rows, it is the
                          ;; next block header, a "Dep./Ret." row, or the
                          ;; weekday reminder in column L.  LABEL-ROW-P
                          ;; covers all four.
                          (time-row-empty (label-row-p time-row)))
                     (flet ((cell (row col)
                              (if row (row-cell row col) ""))
                            (passengers (col)
                              ;; COLLECT-PASSENGERS's values for COL, with
                              ;; rows counted from this header row.
                              (multiple-value-bind (initials indexes open)
                                  (collect-passengers rows (+ i pass-offset) col 10)
                                (flet ((offsets (indexes)
                                         (mapcar (lambda (index) (- index i)) indexes)))
                                  (values initials (offsets indexes) (offsets open))))))
                       (loop for (vehicle dep-col ret-col) in *vehicles*
                             do (multiple-value-bind (dep dep-rows dep-open) (passengers dep-col)
                                  (multiple-value-bind (ret ret-rows ret-open) (passengers ret-col)
                                    (push (make-trip
                                           :day current-day
                                           :date current-date
                                           :vehicle vehicle
                                           :destination (cell dest-row dep-col)
                                           :departure (cell (unless time-row-empty time-row) dep-col)
                                           :return-time (cell (unless time-row-empty time-row) ret-col)
                                           :dep-passengers dep
                                           :ret-passengers ret
                                           :dep-passenger-rows dep-rows
                                           :ret-passenger-rows ret-rows
                                           :dep-open-rows dep-open
                                           :ret-open-rows ret-open
                                           :block-start-row (1+ i)
                                           :dep-col dep-col
                                           :ret-col ret-col
                                           :sheet-name sheet-name)
                                          trips)))))))))
    (nreverse trips)))

(defun find-trips (trips &key (date nil date-p) destination)
  "Return trips on DATE, a DATE-KEY, and/or to DESTINATION (a case-insensitive
   substring).  Both filters must match when provided.  A blank DESTINATION
   filter matches no trips, so callers must use NIL (not \"\") to mean \"any
   destination\"; a DATE given as NIL matches none either, nor does any DATE
   match a trip without one."
  (remove-if-not
   (lambda (tr)
     (and (or (not date-p)
              (and date (eql date (trip-date tr))))
          (or (null destination)
              (and (non-blank-p destination)
                   (non-blank-p (trip-destination tr))
                   (search (string-upcase destination)
                           (string-upcase (trip-destination tr)))))))
   trips))

(defun print-trip (trip &optional (stream t))
  "Pretty-print a trip summary."
  (format stream "~a | ~a | ~a | Dep: ~a | Ret: ~a | Pax: ~{~a~^, ~}~@[ [~a]~]~%"
          (trip-day trip)
          (trip-vehicle trip)
          (trip-destination trip)
          (trip-departure trip)
          (trip-return-time trip)
          (trip-dep-passengers trip)
          (trip-sheet-name trip)))

;;; --- Conflict detection ---
;;;
;;; A slot on the sheet is one vehicle on one day, so the only way a van is
;;; booked twice in a day is a second block for that day.  PARSE-SCHEDULE
;;; supports that (a block header whose column A is blank carries the previous
;;; day forward), and FIND-EMPTY-SLOT would otherwise hand out the blank slot
;;; in the second block while the van is on the road for the first.  These
;;; functions are what stops that, and what stops somebody being written onto
;;; two trips that run at the same time.

(defparameter *clock-in-cell-regex*
  "(?i)(?<!\\d)(?:\\d{1,2}(?:[:.]\\d{2}(?:\\s*[ap]\\.?m\\.?)?|\\s*[ap]\\.?m\\.?)|\\d{4}(?!\\d)(?:\\s*[ap]\\.?m\\.?)?)"
  "Regex matching a time of day written inside other text: hours with minutes
or am/pm, or both (\"12:30 pm\", \"4:55\", \"9am\"), or four digits, the
24-hour clock's hours and minutes without a colon (\"1730\").  A bare number
of one to three digits is not taken for a time.")

(defun cell-clock (cell)
  "PARSE-CLOCK's two values for CELL, a time cell of the sheet, read as a
whole or, when it is not a time as a whole, by its first time of day
(*CLOCK-IN-CELL-REGEX*): people mark cells by hand (\"*12:30 pm\")."
  (when cell
    (multiple-value-bind (minutes evening-too) (parse-clock cell)
      (if minutes
          (values minutes evening-too)
          (let ((span (cl-ppcre:scan-to-strings *clock-in-cell-regex* cell)))
            (and span (parse-clock span)))))))

(defun sheet-clock (cell &optional departure)
  "Minutes since midnight for the time of day CELL, a time cell of the sheet,
shows, or NIL (CELL-CLOCK).  A time left unread costs its leg the reminder
and its trip the clash window.  When DEPARTURE, the cell of the departure
CELL returns from, is given, a return without am or pm that would come at or
before it is in the evening when that puts it after the departure: after an
8:30 pm departure \"1130\" is 11:30 pm, as RESOLVE-TIMES reads a booking's
\"8:30 pm to 11:30\"."
  (multiple-value-bind (minutes evening-too) (cell-clock cell)
    (let ((leaves (and minutes evening-too departure (sheet-clock departure))))
      (if (and leaves (<= minutes leaves) (< leaves (+ minutes 720)))
          (+ minutes 720)
          minutes))))

(defun request-window (dep-time ret-time)
  "Return (values START END), minutes since midnight, for a trip leaving at
DEP-TIME and back at RET-TIME, or NIL when either is blank, unreadable, or
the two do not run forwards -- a return before its departure cannot be read
as a window, and a trip carrying on past midnight is one such pair.  An
unreadable time must not be taken for midnight, as DEPARTURE-MINUTES takes it.
The window is bhw/acl2's REQUEST-WINDOW of the times SHEET-CLOCK reads, the
return's after the departure."
  (let ((window (acl2:request-window (sheet-clock dep-time)
                                     (sheet-clock ret-time dep-time))))
    (when window
      (values (first window) (second window)))))

(defun trip-window (trip)
  "Return (values START END), minutes since midnight, for TRIP's departure and
return times, or NIL when they cannot be read as a window (REQUEST-WINDOW)."
  (request-window (trip-departure trip) (trip-return-time trip)))

(defun trip-blocks-window-p (trip start end)
  "True when the booked TRIP stands in the way of a trip running START to END
on the same day: bhw/acl2's TRIP-BLOCKS-WINDOW-P, by which a booked trip whose
own times cannot be read blocks unconditionally, and windows are half-open."
  (multiple-value-bind (trip-start trip-end) (trip-window trip)
    (acl2:trip-blocks-window-p (booked-trip-p trip)
                               (and trip-start (list trip-start trip-end))
                               start end)))

(defun vehicle-conflicts (trips date vehicle start end &key exclude)
  "The booked TRIPS that already have VEHICLE out on DATE over a window
overlapping START to END.  EXCLUDE is the slot about to be written, which
never conflicts with itself."
  (remove-if-not (lambda (tr)
                   (and (eq (trip-vehicle tr) vehicle)
                        (not (eq tr exclude))
                        (trip-blocks-window-p tr start end)))
                 (find-trips trips :date date)))

(defun passenger-conflicts (trips date passengers start end &key exclude)
  "An alist of (PASSENGER . TRIP) naming each of PASSENGERS already written
onto a booked trip on DATE that overlaps START to END, whatever vehicle that
trip uses.  EXCLUDE is the trip being booked or joined, which is not a
conflict with itself.  Someone on two overlapping trips is reported once,
against the first."
  (let ((candidates (remove-if-not (lambda (tr)
                                     (and (not (eq tr exclude))
                                          (trip-blocks-window-p tr start end)))
                                   (find-trips trips :date date))))
    (loop for p in passengers
          for clash = (find-if (lambda (tr)
                                 (member p (trip-passengers tr) :test #'string-equal))
                               candidates)
          when clash collect (cons p clash))))

(defun format-vehicle-conflicts (vehicle date conflicts)
  "The report for CONFLICTS, the trips that already have VEHICLE out on DATE."
  (with-output-to-string (s)
    (format s "The ~a is already out on ~a over those times, so nothing was booked:~%"
            vehicle (day-name date))
    (dolist (tr conflicts) (print-trip tr s))))

(defun format-passenger-conflicts (date conflicts)
  "The report for CONFLICTS, an alist of (passenger . trip) from
PASSENGER-CONFLICTS.  Nobody is booked when one person clashes: half a request
written to a shared sheet is harder to make sense of than a refused one, and
the reply names who has to be left out."
  (with-output-to-string (s)
    (format s "~{~a~^, ~} ~:[are~;is~] already booked on ~a over those times, so nothing was booked:~%"
            (mapcar #'car conflicts) (null (rest conflicts)) (day-name date))
    (dolist (tr (remove-duplicates (mapcar #'cdr conflicts) :test #'eq :from-end t))
      (print-trip tr s))))

(defun booking-obstacle (trips date vehicle passengers start end &key exclude)
  "The reason a booking of VEHICLE on DATE for PASSENGERS running START to END
cannot go ahead against TRIPS, as a report ready to print, or NIL when nothing
stands in its way.  EXCLUDE is the slot being written.  A NIL START or END
means the request carries no readable window, so no overlap can be judged and
none is claimed."
  (when (and start end)
    (let ((veh (vehicle-conflicts trips date vehicle start end :exclude exclude)))
      (if veh
          (format-vehicle-conflicts vehicle date veh)
          (let ((pax (passenger-conflicts trips date passengers start end
                                          :exclude exclude)))
            (when pax (format-passenger-conflicts date pax)))))))

(defun refresh-trip (trip)
  "Re-read TRIP's own week sheet and return (values FRESH-TRIP FRESH-TRIPS):
that same slot as the sheet now has it -- matched by block start row and
departure column -- and every trip on the sheet.  Returns (values TRIP NIL)
when TRIP carries no sheet name, since there is then nothing to re-read, and
(values NIL FRESH-TRIPS) when the block has gone.

Every booking is decided against a snapshot taken before the request was
parsed (FETCH-ALL-TRIPS, or the caller's own :TRIPS), and two Slack messages
seconds apart both work from that one snapshot.  Everything that writes goes
through here first, so the second request sees what the first one booked."
  (let ((sheet (trip-sheet-name trip)))
    (if (null sheet)
        (values trip nil)
        (let ((fresh (sheet-trips sheet)))
          (values (find-if (lambda (tr)
                             (and (eql (trip-block-start-row tr)
                                       (trip-block-start-row trip))
                                  (eql (trip-dep-col tr) (trip-dep-col trip))))
                           fresh)
                  fresh)))))

(defparameter *destination-row-offset* 1
  "How many rows below its header row a block's destinations are written.")

(defparameter *time-row-offset* 3
  "How many rows below its header row a block's times are written.")

(defun write-cell (trip col row-offset value)
  "Write VALUE to the cell of TRIP's sheet in column COL (0-indexed),
ROW-OFFSET rows below TRIP's block header."
  (write-range (format nil "~a~a" (col-letter col) (+ (trip-block-start-row trip) row-offset))
               (list (list value))
               :sheet-name (trip-sheet-name trip)))

(defun write-column (trip col row-offset values)
  "Write VALUES, a list of cell values, down column COL (0-indexed) of TRIP's
sheet, from ROW-OFFSET rows below TRIP's block header.  Writes nothing when
VALUES is empty."
  (when values
    (let ((letter (col-letter col))
          (first-row (+ (trip-block-start-row trip) row-offset)))
      (write-range (format nil "~a~a:~a~a" letter first-row
                           letter (+ first-row (length values) -1))
                   (mapcar #'list values)
                   :sheet-name (trip-sheet-name trip)))))

(defun rows-for-newcomers (passenger-rows open-rows count)
  "The rows COUNT more passengers are written to in a column whose passengers
are on PASSENGER-ROWS and whose blank rows are OPEN-ROWS (a TRIP's, counted
from its block's header row): the first COUNT of the blank rows below its
first passenger, or of all of them when it has nobody.  So a gap left by
someone taken off is filled before the rows under the last passenger, and
nobody written below the gap is written over; a blank row above the first
passenger stays blank, as the first drives.  NIL when fewer than COUNT are
left."
  (let ((rows (if passenger-rows
                  (remove-if (lambda (row) (< row (first passenger-rows))) open-rows)
                  open-rows)))
    (when (<= count (length rows))
      (subseq rows 0 count))))

(defun write-column-rows (trip col rows values)
  "Write VALUES down column COL of TRIP's sheet, each to the row in the same
place in ROWS (ascending, counted from TRIP's block header): one write for
each run of consecutive rows."
  (loop while rows
        do (let ((run (loop for (row next) on rows
                            count t
                            while (eql next (1+ row)))))
             (write-column trip col (first rows) (subseq values 0 run))
             (setf rows (nthcdr run rows)
                   values (nthcdr run values)))))

(defun passenger-writes (trip passengers)
  "Where PASSENGERS go in TRIP's columns: (COL NEWCOMERS ROWS) for its dep
column and its ret column, NEWCOMERS being those of PASSENGERS not on that
leg already, and ROWS the rows ROWS-FOR-NEWCOMERS gives them, NIL when the
column has no room for them.  A column's newcomers so go to the blank rows
PARSE-SCHEDULE found in it, gaps first, and never over a passenger or a
note, nor past its passenger rows, where the weekday label or the next
block is.  The second value is true when every column has room for its
newcomers."
  (let ((writes (loop for (col existing passenger-rows open-rows)
                        in (list (list (trip-dep-col trip) (trip-dep-passengers trip)
                                       (trip-dep-passenger-rows trip) (trip-dep-open-rows trip))
                                 (list (trip-ret-col trip) (trip-ret-passengers trip)
                                       (trip-ret-passenger-rows trip) (trip-ret-open-rows trip)))
                      for newcomers = (filter-new-passengers passengers existing)
                      collect (list col newcomers
                                    (rows-for-newcomers passenger-rows open-rows
                                                        (length newcomers))))))
    (values writes
            (loop for (nil newcomers rows) in writes
                  always (or (null newcomers) rows)))))

(defun write-newcomers (trip writes)
  "Write the newcomers of WRITES, as PASSENGER-WRITES gives them for TRIP,
to their rows."
  (loop for (col newcomers rows) in writes
        do (write-column-rows trip col rows newcomers)))

(defun write-passengers (trip passengers)
  "Write PASSENGERS (list of initials) into TRIP's dep and ret columns, and
return TRIP, or NIL, having printed why, when a column has no room for them.
   Passengers already present in a column are skipped for that column.
   Writes to the spreadsheet using the trip's sheet-name, to the rows
   PASSENGER-WRITES picks.
   TRIP must be current: the rows written are those it found blank, so a
   stale TRIP writes over whoever was added since.
   ADD-PASSENGERS is the entry point that guarantees that."
  (multiple-value-bind (writes room) (passenger-writes trip passengers)
    (let ((added (remove-duplicates (loop for (nil newcomers) in writes append newcomers)
                                    :test #'string-equal)))
      (cond
        ((not room)
         (format t "The ~a trip to ~a on ~a has no blank row left for ~{~a~^, ~}, so nobody was added.~%"
                 (trip-vehicle trip) (trip-destination trip) (trip-day trip) added)
         nil)
        (t
         (write-newcomers trip writes)
         (let ((skipped (set-difference passengers added :test #'string-equal)))
           (when added
             (format t "Added ~{~a~^, ~} to ~a ~a trip (~a)~%"
                     added (trip-vehicle trip) (trip-destination trip) (trip-day trip)))
           (when skipped
             (format t "Skipped (already booked): ~{~a~^, ~}~%" skipped)))
         trip)))))

(defun add-passengers (trip passengers &key (verify t))
  "Add PASSENGERS (list of initials) to TRIP in both dep and ret columns, and
return the trip written to, or NIL when nothing was written.

Unless VERIFY is NIL, TRIP's sheet is re-read first (REFRESH-TRIP) and the
write goes to the slot as it now stands: TRIP may have been parsed minutes
ago, and appending after a stale passenger count writes over whoever was added
since.  Anyone already on another trip that day whose times overlap this one
is refused, and then nobody is added at all (see FORMAT-PASSENGER-CONFLICTS).
VERIFY NIL writes against TRIP as given, for a caller that has just read it."
  (multiple-value-bind (current fresh-trips)
      (if verify (refresh-trip trip) (values trip nil))
    (cond
      ((null current)
       (format t "The ~a block for ~a is no longer on the ~a sheet, so nobody was added.~%"
               (trip-vehicle trip) (trip-day trip) (trip-sheet-name trip))
       nil)
      (t
       (multiple-value-bind (start end) (trip-window current)
         (let ((clashes (when (and start end fresh-trips)
                          (passenger-conflicts fresh-trips (trip-date current)
                                               passengers start end
                                               :exclude current))))
           (cond
             (clashes (princ (format-passenger-conflicts (trip-date current) clashes))
                      nil)
             (t (write-passengers current passengers)))))))))

(defun find-empty-slot (trips date &optional preferred-vehicle start end)
  "Find an empty vehicle slot for DATE, a DATE-KEY. If PREFERRED-VEHICLE given, try that first.
   Otherwise try *auto-vehicles* in priority order.
   When START and END (minutes since midnight) are both given, a vehicle
   already out on DATE over an overlapping window is passed over even though
   the slot in this block is blank: the sheet can carry more than one block
   for a day, and the van cannot be in two places at once.
   Returns the empty trip struct or NIL."
  (let ((day-trips (find-trips trips :date date))
        (try-order (if preferred-vehicle
                       (list preferred-vehicle)
                       *auto-vehicles*)))
    (some (lambda (veh)
            (unless (and start end
                         (vehicle-conflicts day-trips date veh start end))
              (find-if (lambda (tr)
                         (and (eq (trip-vehicle tr) veh)
                              (not (non-blank-p (trip-destination tr)))
                              (not (non-blank-p (trip-departure tr)))))
                       day-trips)))
          try-order)))

(defun report-no-slot (trips date vehicle start end)
  "Say why CREATE-BOOKING found nowhere to write on DATE.  A vehicle that is
merely out over the requested window is a different answer from a day whose
slots are all taken, and only the first tells the asker that another time
would work."
  (let ((clashes (when (and start end)
                   (loop for veh in (if vehicle (list vehicle) *auto-vehicles*)
                         append (vehicle-conflicts trips date veh start end)))))
    (if clashes
        (progn
          (format t "No vehicle is free on ~a between those times~@[ (tried ~a only)~]. Already out:~%"
                  (day-name date) vehicle)
          (dolist (tr clashes) (print-trip tr)))
        (format t "No available vehicle slots for ~a~@[ (tried ~a only)~].~%"
                (day-name date) vehicle))))

(defun choose-slot (trips date passengers dep-time ret-time &key vehicle)
  "The blank slot on DATE that a new booking of PASSENGERS leaving at DEP-TIME
and back at RET-TIME would be written to, judged against TRIPS, or NIL,
having printed why, when there is none.  VEHICLE is as for CREATE-BOOKING,
which describes the checks."
  (multiple-value-bind (start end) (request-window dep-time ret-time)
    (let ((slot (find-empty-slot trips date vehicle start end)))
      (if (null slot)
          (progn (report-no-slot trips date vehicle start end) nil)
          (let ((obstacle (booking-obstacle trips date (trip-vehicle slot) passengers
                                            start end :exclude slot)))
            (if obstacle
                (progn (princ obstacle) nil)
                slot))))))

(defun write-booking (slot date destination dep-time ret-time passengers &key (verify t))
  "Write a new booking into SLOT, the blank slot CHOOSE-SLOT picked on DATE,
and return the slot written, or NIL, having printed why, when nothing was.
Unless VERIFY is NIL, SLOT's sheet is re-read immediately before the first
write (REFRESH-TRIP) and CHOOSE-SLOT's checks run again against it, so a
booking decided on a stale snapshot cannot write over one made since.
The passengers go to the blank rows of SLOT's columns (PASSENGER-WRITES), so
a note written there (\"unavailable\") is not written over; when they do not
fit, nothing is written at all."
  (when verify
    (multiple-value-bind (start end) (request-window dep-time ret-time)
      (multiple-value-bind (current fresh-trips) (refresh-trip slot)
        (cond
          ((null current)
           (format t "The ~a block for ~a is no longer on the ~a sheet, so nothing was booked.~%"
                   (trip-vehicle slot) (day-name date) (trip-sheet-name slot))
           (return-from write-booking nil))
          ((booked-trip-p current)
           (format t "The ~a was booked for ~a while this request was being handled, so nothing was written:~%"
                   (trip-vehicle current) (day-name date))
           (print-trip current)
           (return-from write-booking nil))
          (fresh-trips
           (let ((obstacle (booking-obstacle fresh-trips date (trip-vehicle current)
                                             passengers start end :exclude current)))
             (when obstacle
               (princ obstacle)
               (return-from write-booking nil)))))
        (setf slot current))))
  (multiple-value-bind (writes room) (passenger-writes slot passengers)
    (unless room
      (format t "The ~a on ~a has no blank row left for ~{~a~^, ~}, so nothing was booked.~%"
              (trip-vehicle slot) (day-name date) passengers)
      (return-from write-booking nil))
    (let ((dep-col (trip-dep-col slot))
          (ret-col (trip-ret-col slot)))
      (write-cell slot dep-col *destination-row-offset* destination)
      (write-cell slot dep-col *time-row-offset* dep-time)
      (write-cell slot ret-col *time-row-offset* ret-time)
      (write-newcomers slot writes)))
  (format t "Created ~a booking on ~a → ~a (~a - ~a) for ~{~a~^, ~}~%"
          (trip-vehicle slot) (day-name date) destination dep-time ret-time passengers)
  slot)

(defun create-booking (trips date destination dep-time ret-time passengers
                       &key vehicle (verify t))
  "Create a new booking in an empty slot. Auto-selects vehicle by priority if not given.
   Returns the trip or NIL when the booking could not be made.

   A vehicle already out on DATE over a window overlapping DEP-TIME to RET-TIME
   is passed over when the vehicle is chosen automatically and refused when it
   was named (FIND-EMPTY-SLOT, REPORT-NO-SLOT), and a passenger already on an
   overlapping trip that day is refused outright (PASSENGER-CONFLICTS).  Both
   checks are skipped when the times cannot be read as a window, since then
   there is no overlap to judge.  CHOOSE-SLOT makes them against TRIPS.

   Unless VERIFY is NIL, the chosen slot's sheet is re-read immediately before
   the first write and both checks run again against it (WRITE-BOOKING), so a
   booking decided on a stale snapshot cannot write over one made since."
  (let ((slot (choose-slot trips date passengers dep-time ret-time :vehicle vehicle)))
    (when slot
      (write-booking slot date destination dep-time ret-time passengers :verify verify))))

(defun sheet-trips (sheet-name)
  "The trips on the tab SHEET-NAME, read afresh (READ-SHEET, PARSE-SCHEDULE)."
  (parse-schedule (read-sheet sheet-name) :sheet-name sheet-name))

(defun fetch-all-trips (&key week)
  "Read and parse the schedule for every week sheet (see WEEK-SHEETS), or only
   WEEK (a sheet name such as \"Apr 20-26\") when given.  Returns a list of
   TRIP structs."
  (mapcan #'sheet-trips (if week (list week) (week-sheets))))

(defun known-destinations (trips)
  "Return the distinct non-blank destinations found in TRIPS, in the sheet's
   own spelling.  Used as a gazetteer by BOOK-NATURAL."
  (remove-duplicates
   (remove-if-not #'non-blank-p (mapcar #'trip-destination trips))
   :test #'string-equal :from-end t))

(defun known-initials (trips)
  "Return the distinct initials of everyone on TRIPS, out or back, upcased.
Used by BOOK-NATURAL so a request can name them in lowercase."
  (remove-duplicates
   (loop for trip in trips
         append (loop for cell in (trip-passengers trip)
                      when (cl-ppcre:scan "^[A-Za-z]{2,3}$" cell)
                        collect (string-upcase cell)))
   :test #'string= :from-end t))

;;; --- Proposals ---
;;;
;;; A booking is decided and written in two steps, so the bot can show the
;;; asker what it is about to write and wait for a yes: PROPOSE-BOOKING makes
;;; every decision and check BOOK makes and writes nothing, and
;;; COMMIT-BOOKING writes what it decided.  The answer can take minutes, so
;;; COMMIT-BOOKING re-reads the sheet and checks again before the first write.

(defstruct proposal
  "A booking PROPOSE-BOOKING found room for, not yet written.  ACTION is
:JOIN, adding PASSENGERS to the booked trip SLOT, or :CREATE, filling the
blank SLOT with DESTINATION, DEP-TIME, RET-TIME and PASSENGERS, on DATE, a
DATE-KEY (PROPOSAL-DAY is its name).  TRIP is SLOT as it will read once written, to show the
asker; TRIPS the schedule the booking was decided against.  REQUEST is the
BOOKING-REQUEST it was read from, when it came from words (PROPOSE-NATURAL),
for REVISE-PROPOSAL to change."
  action date slot trip passengers destination dep-time ret-time trips request)

(defun proposal-day (proposal)
  "The day PROPOSAL is for, as the bot writes it: \"Monday April 20\"."
  (day-name (proposal-date proposal)))

(defun propose-join (trips target passengers)
  "The PROPOSAL adding PASSENGERS to TARGET, a booked trip among TRIPS, or
NIL, having printed why, when nobody would be added: everyone named is on it
already, or somebody is on another trip that day whose times overlap it (the
check ADD-PASSENGERS makes again before writing)."
  (let ((new-dep (filter-new-passengers passengers (trip-dep-passengers target)))
        (new-ret (filter-new-passengers passengers (trip-ret-passengers target))))
    (if (not (or new-dep new-ret))
        (progn
          (format t "~{~a~^, ~} ~:[are~;is~] already on the ~a trip to ~a on ~a, so there is nobody to add.~%"
                  passengers (null (rest passengers))
                  (trip-vehicle target) (trip-destination target) (trip-day target))
          nil)
        (multiple-value-bind (start end) (trip-window target)
          (let ((clashes (when start
                           (passenger-conflicts trips (trip-date target) passengers
                                                start end :exclude target))))
            (if clashes
                (progn (princ (format-passenger-conflicts (trip-date target) clashes))
                       nil)
                (let ((joined (copy-trip target)))
                  (setf (trip-dep-passengers joined) (append (trip-dep-passengers target) new-dep)
                        (trip-ret-passengers joined) (append (trip-ret-passengers target) new-ret))
                  (make-proposal :action :join :date (trip-date target) :slot target
                                 :trip joined :passengers passengers
                                 :destination (trip-destination target) :trips trips))))))))

(defun propose-create (trips date destination dep-time ret-time passengers &key vehicle)
  "The PROPOSAL for a new booking on DATE (CREATE-BOOKING's arguments), or
NIL, having printed why, when no slot can take it (CHOOSE-SLOT)."
  (let ((slot (choose-slot trips date passengers dep-time ret-time :vehicle vehicle)))
    (when slot
      (let ((filled (copy-trip slot)))
        (setf (trip-destination filled) destination
              (trip-departure filled) dep-time
              (trip-return-time filled) ret-time
              (trip-dep-passengers filled) passengers
              (trip-ret-passengers filled) passengers)
        (make-proposal :action :create :date date :slot slot :trip filled
                       :passengers passengers :destination destination
                       :dep-time dep-time :ret-time ret-time :trips trips)))))

(defun propose-booking (date destination passengers &key dep-time ret-time vehicle week trips)
  "Decide the booking BOOK would make, with BOOK's arguments, and return it
as a PROPOSAL without writing anything; COMMIT-BOOKING writes it.  Returns
NIL, having printed why, when BOOK would write nothing: no sheet covers DATE,
no vehicle is free, a van or a passenger clashes, or everyone named is on
the trip being joined already.  Signals BOOKING-INCOMPLETE as BOOK does."
  (let* ((all-trips (or trips (fetch-all-trips :week week)))
         (matches (find-trips all-trips :date date :destination destination)))
    (cond
      (matches
       (propose-join all-trips (first matches) passengers))
      ((null (find-trips all-trips :date date))
       (format t "No schedule sheet covers ~a yet, so nothing can be booked for that day. Ask the van steward to add that week's tab.~%"
               (day-name date))
       nil)
      ((and dep-time ret-time)
       (propose-create all-trips date destination dep-time ret-time passengers
                       :vehicle vehicle))
      (t
       (error 'booking-incomplete
              :missing (remove nil (list (unless dep-time :dep-time)
                                         (unless ret-time :ret-time)))
              :understood (append (list :destination destination :day (day-name date)
                                        :passengers passengers)
                                  (when dep-time (list :dep-time dep-time))
                                  (when ret-time (list :ret-time ret-time))
                                  (when vehicle (list :vehicle vehicle)))
              :preamble (format nil "No existing trip to ~a on ~a to join, so this would be a new booking."
                                destination (day-name date)))))))

(defun commit-booking (proposal)
  "Write PROPOSAL to the sheet and return the trip written to, or NIL, having
printed why, when nothing was written.  What was written is printed too.
The proposal's sheet is re-read first and PROPOSE-BOOKING's checks are made
again against it (ADD-PASSENGERS, WRITE-BOOKING): an answer can take
minutes, and a booking made meanwhile must not be written over."
  (ecase (proposal-action proposal)
    (:join
     (add-passengers (proposal-slot proposal) (proposal-passengers proposal)))
    (:create
     (write-booking (proposal-slot proposal) (proposal-date proposal)
                    (proposal-destination proposal)
                    (proposal-dep-time proposal) (proposal-ret-time proposal)
                    (proposal-passengers proposal)))))

(defun book (date destination passengers &key dep-time ret-time vehicle week trips)
  "Book PASSENGERS for a trip on DATE, a DATE-KEY, to DESTINATION.
   If an existing trip matches, adds passengers to it (no times needed).
   If no week sheet covers DATE (the sheet has no blocks for it), says so and
   returns NIL rather than asking for times or reporting full vehicles.
   Otherwise creates a new booking, which requires DEP-TIME and RET-TIME; when
   either is missing, signals BOOKING-INCOMPLETE so the caller can ask for them.
   VEHICLE can override automatic selection (DGH > LGH > Chevy).
   WEEK is the sheet name (e.g. \"Apr 20-26\"). If omitted, searches all weeks.
   TRIPS, when given, is a pre-fetched list from FETCH-ALL-TRIPS and skips the
   initial read; the sheet being written is re-read before the write either
   way (REFRESH-TRIP).
   Nothing is written over a conflict: a van already out at that time, a
   passenger already on an overlapping trip that day, or a slot booked by
   somebody else since TRIPS was read.  The reason is printed and NIL
   returned, as for a day with no free slots.
   This is PROPOSE-BOOKING followed by COMMIT-BOOKING, for a caller with
   nobody to ask whether the booking is the one they meant."
  (let ((proposal (propose-booking date destination passengers
                                   :dep-time dep-time :ret-time ret-time
                                   :vehicle vehicle :week week :trips trips)))
    (when proposal
      (commit-booking proposal))))

(defun propose-request (req trips)
  "PROPOSE-BOOKING for REQ, a BOOKING-REQUEST, against TRIPS; the proposal
returned keeps REQ."
  (let ((proposal (propose-booking (date-key (booking-request-day-datetime req))
                                   (booking-request-destination req)
                                   (booking-request-passengers req)
                                   :dep-time (booking-request-dep-time req)
                                   :ret-time (booking-request-ret-time req)
                                   :vehicle (booking-request-vehicle req)
                                   :trips trips)))
    (when proposal
      (setf (proposal-request proposal) req))
    proposal))

(defun readable-initials (trips registered-initials)
  "The initials a request may write in lowercase: REGISTERED-INITIALS and
those of everyone on TRIPS (KNOWN-INITIALS)."
  (union registered-initials (known-initials trips) :test #'string=))

(defun propose-natural (text &key week registered-initials)
  "PROPOSE-BOOKING from free-form English TEXT: the PROPOSAL BOOK-NATURAL
would write, or NIL, having printed why, when it would write nothing.

TEXT is parsed by bhw/slack-bot/BOOKING-NLP:PARSE-BOOKING.  Destination, day
and passengers are required; if any is missing, BOOKING-INCOMPLETE is signalled
and its report tells the user what was understood and how to phrase the
missing pieces.  That happens before the sheet is read, unless TEXT has a
lowercase word that may be someone's initials (POSSIBLE-INITIALS): then the
sheet is read first, so the report does not ask for passengers it was given.
Times are optional when an existing trip matches; otherwise PROPOSE-BOOKING
signals BOOKING-INCOMPLETE for the absent time(s).
The sheet's own destination spellings are used as a gazetteer so \"the SHMS
trip\" joins the existing SHMS trip, and the initials on it, together with
REGISTERED-INITIALS (the bot's `/iam` and `/subscribe` registrations), let
TEXT name passengers in lowercase: \"bw and mm\".  WEEK restricts the search
to one sheet."
  (let ((req (parse-booking text :known-initials registered-initials))
        (trips nil))
    (flet ((incomplete ()
             (remove-if-not (lambda (slot) (member slot '(:destination :day :passengers)))
                            (booking-request-missing req)))
           (read-sheet-and-reparse ()
             (setf trips (fetch-all-trips :week week)
                   req (parse-booking text
                                      :known-destinations (known-destinations trips)
                                      :known-initials (readable-initials
                                                       trips registered-initials)))))
      (when (and (incomplete) (possible-initials text))
        (read-sheet-and-reparse))
      (when (incomplete)
        (error 'booking-incomplete
               :missing (incomplete)
               :understood (booking-request-understood req)
               :text text))
      (unless trips
        (read-sheet-and-reparse))
      (propose-request req trips))))

(defun revise-proposal (proposal text &key registered-initials)
  "PROPOSAL, which PROPOSE-NATURAL made, with the changes TEXT asks for (the
words after `edit`, read by REVISE-BOOKING), proposed afresh against a new
read of the sheet.  Returns (values REVISED CHANGED): CHANGED lists the
pieces TEXT named, and REVISED is the new PROPOSAL, or NIL, having printed
why, when the changed booking cannot be made.  When TEXT names no change,
both are NIL and nothing is printed.  Signals BOOKING-INCOMPLETE as
PROPOSE-BOOKING does, when the change leaves a new booking without times.
REGISTERED-INITIALS is as for PROPOSE-NATURAL."
  (let ((trips (fetch-all-trips)))
    (multiple-value-bind (req changed)
        (revise-booking (proposal-request proposal) text
                        :known-destinations (known-destinations trips)
                        :known-initials (readable-initials trips registered-initials))
      (values (and changed (propose-request req trips))
              changed))))

(defun book-natural (text &key week registered-initials)
  "Book from free-form English TEXT, e.g.

  (book-natural \"book a van for swimming next Tuesday for CG and BW at 7 pm to 9 pm\")
  (book-natural \"Can BW and MM take the DGH to the dentist tomorrow, leaving at 8:30 and back around 11?\")
  (book-natural \"add GG to the SHMS trip on Thursday\")

This is PROPOSE-NATURAL, which describes how TEXT is read, followed by
COMMIT-BOOKING."
  (let ((proposal (propose-natural text :week week
                                        :registered-initials registered-initials)))
    (when proposal
      (commit-booking proposal))))

(defun discover-week-sheets ()
  "Return the names of the spreadsheet's tabs that parse as a
week range (see PARSE-WEEK-RANGE), in tab order.  Helper tabs such as
\"Dates\" or \"Blank Temp\" are dropped so they are never read as schedules."
  (remove-if-not #'parse-week-range (sheet-tabs)))

(defun week-sheets (&key refresh)
  "Return the names of the week sheets to search.
When *WEEKS* is non-NIL it is returned as is.  Otherwise the week tabs are
discovered from the spreadsheet (DISCOVER-WEEK-SHEETS) and cached for
*WEEK-SHEETS-CACHE-SECONDS*; REFRESH forces a new fetch."
  (or *weeks*
      (let ((now (get-universal-time))
            (cache *week-sheets-cache*))
        (if (and cache (not refresh)
                 (< (- now (car cache)) *week-sheets-cache-seconds*))
            (cdr cache)
            (let ((sheets (discover-week-sheets)))
              (setf *week-sheets-cache* (cons now sheets))
              sheets)))))

(defun find-week-sheet (target-dt)
  "Return the sheet-name from WEEK-SHEETS whose date range covers TARGET-DT
\(inclusive), or NIL if none match."
  (let ((target-key (date-key target-dt)))
    (first (find-week-sheets-in-range target-key target-key))))

(defun vehicle-phrase (vehicle)
  "VEHICLE, a key of *VEHICLES*, as a sentence names it: \"the DGH\", \"the
Chevy\", \"a personal vehicle\".  NIL for no vehicle."
  (case vehicle
    ((nil) nil)
    (:chevy "the Chevy")
    (:personal "a personal vehicle")
    (t (format nil "the ~a" vehicle))))

(defun name-other-passengers (lead others)
  "LEAD, a reminder's sentence naming a leg's driver, finished with OTHERS,
the leg's passengers besides its driver."
  (cond
    ((null others)
     (format nil "~a with no other passengers." lead))
    ((null (rest others))
     (format nil "~a and ~a is a passenger." lead (first others)))
    (t
     (format nil "~a and ~{~a~^, ~} are passengers." lead others))))

(defun drives-p (initial passengers)
  "True when INITIAL drives a leg whose PASSENGERS are as listed: the driver
is the first of them."
  (and passengers (string-equal initial (first passengers))))

(defun day-trips (date)
  "The trips in the block for DATE, a LOCAL-TIME timestamp, of the week sheet
that covers it, read afresh, or NIL when no sheet covers it.  The sheet's name
is the second value."
  (let ((sheet (find-week-sheet date)))
    (when sheet
      (values (find-trips (sheet-trips sheet) :date (date-key date))
              sheet))))

(defun remind-departure (trip)
  "Return the reminder for TRIP's departure, the same for everyone on it: the
driver (the first of its dep-passengers), the vehicle (VEHICLE-PHRASE), the
destination, the time, and the other passengers."
  (destructuring-bind (&optional driver &rest others) (trip-dep-passengers trip)
    (name-other-passengers
     (format nil "~a is the driver~@[ of ~a~] for a trip to ~a departing at ~a"
             driver (vehicle-phrase (trip-vehicle trip))
             (trip-destination trip) (trip-departure trip))
     others)))

(defun remind-driver (driver &optional (day-phrase "today"))
  "Return a string summarizing the trips DRIVER (e.g. \"BW\") is driving on
DAY-PHRASE (a day as PARSE-DAY reads it, defaults to today).
The driver is the first initial in dep-passengers.  Each trip is worded by
REMIND-DEPARTURE.  If multiple trips match, all are listed in one string
separated by spaces."
  (let* ((day-dt (parse-day day-phrase))
         (day-str (format-booking-day day-dt)))
    (multiple-value-bind (trips sheet) (day-trips day-dt)
      (let ((driver-trips (remove-if-not
                           (lambda (tr) (drives-p driver (trip-dep-passengers tr)))
                           trips)))
        (cond ((null sheet)
               (format nil "No schedule sheet covers ~a." day-str))
              ((null driver-trips)
               (format nil "~a is not driving on ~a." driver day-str))
              (t
               (format nil "~{~a~^ ~}" (mapcar #'remind-departure driver-trips))))))))

(defun remind-return (trip)
  "Return the reminder for TRIP's return leg, the same for everyone on it,
worded like REMIND-DEPARTURE's: the driver (the first of its ret-passengers),
the vehicle, where it comes back from, the time, and the other passengers."
  (destructuring-bind (&optional driver &rest others) (trip-ret-passengers trip)
    (name-other-passengers
     (format nil "~a is the driver~@[ of ~a~] for the return from ~a at ~a"
             driver (vehicle-phrase (trip-vehicle trip))
             (trip-destination trip) (trip-return-time trip))
     others)))

(defun leg-passengers (trip leg)
  "The passengers of TRIP's LEG, :DEPARTURE or :RETURN, its driver first."
  (ecase leg
    (:departure (trip-dep-passengers trip))
    (:return (trip-ret-passengers trip))))

(defun remind-change (reminded trip leg)
  "Return the alert that the passengers of a trip's LEG, :DEPARTURE or
:RETURN, have changed since its reminder, the same for everyone who had the
reminder: REMINDED is the trip as it read when the reminder was sent, TRIP
the trip as it reads now.  It says who was added, who removed and who drives
instead, then the leg as it reads now in the words of REMIND-DEPARTURE or
REMIND-RETURN, or, when nobody is left on it, the leg as it was reminded.
NIL when nothing changed: the same driver (the first) and the same people,
whatever the order of those after the driver and the case of the initials."
  (let* ((before (leg-passengers reminded leg))
         (after (leg-passengers trip leg))
         (added (filter-new-passengers after before))
         (removed (filter-new-passengers before after))
         (driver (and before after
                      (string-not-equal (first before) (first after))
                      (first after)))
         (changes (remove nil (list (and added (format nil "~{~a~^, ~} added" added))
                                    (and removed (format nil "~{~a~^, ~} removed" removed))
                                    (and driver (format nil "~a drives instead of ~a"
                                                        driver (first before)))))))
    (when changes
      (format nil "Passengers changed since your reminder: ~{~a~^; ~}. ~a"
              changes
              (cond ((null after)
                     (format nil (if (eq leg :departure)
                                     "Nobody is on the trip~@[ in ~a~] to ~a departing at ~a now."
                                     "Nobody is on the return~@[ in ~a~] from ~a at ~a now.")
                             (vehicle-phrase (trip-vehicle reminded))
                             (trip-destination reminded)
                             (if (eq leg :departure)
                                 (trip-departure reminded)
                                 (trip-return-time reminded))))
                    ((eq leg :departure) (remind-departure trip))
                    (t (remind-return trip)))))))

(defun todays-trips ()
  "The trips in today's block of the week sheet that covers today, and that
sheet's name (DAY-TRIPS): both NIL when no sheet covers today, and no trips
when the sheet has no block for it.  Reads the sheet afresh on every call."
  (day-trips (today)))

(defun trips-for-passenger-today (initial &optional (trips (todays-trips)))
  "Return the trips of TRIPS, today's by default, with INITIAL among the
dep-passengers, driving (the first of them) or riding.  Used by the slack-bot
reminder scheduler, which reads today's trips once for every subscriber.  NIL
when no sheet covers today or no matching trips exist."
  (remove-if-not
   (lambda (tr)
     (member initial (trip-dep-passengers tr) :test #'string-equal))
   trips))

(defun trips-for-return-passenger-today (initial &optional (trips (todays-trips)))
  "Return the trips of TRIPS, today's by default, with INITIAL among the
ret-passengers, driving the return (the first of them) or riding.  The return
can carry other people than the departure -- someone can go out on one van
and come back on another -- so it is looked up on its own.  Used by the
slack-bot reminder scheduler; NIL when no sheet covers today or no matching
trips exist."
  (remove-if-not
   (lambda (tr)
     (member initial (trip-ret-passengers tr) :test #'string-equal))
   trips))

(defun today-universal-time (time-str &optional departure)
  "Return the CL universal-time at which the 12h TIME-STR (\"8:35 am\") falls
on TODAY, the day whose block TODAYS-TRIPS reads, or NIL when TIME-STR cannot
be read (SHEET-CLOCK, which reads a return after its DEPARTURE).  The day and
the time are both LOCAL-TIME's: the day of CL's own clock put a leg of
tomorrow's block on today's date whenever the two zones disagreed
(BOOKING-NLP:USE-HOST-TIME-ZONE)."
  (let ((mins (sheet-clock time-str departure))
        (day (today)))
    (when mins
      (local-time:timestamp-to-universal
       (local-time:encode-timestamp 0 0 (mod mins 60) (floor mins 60)
                                    (local-time:timestamp-day day)
                                    (local-time:timestamp-month day)
                                    (local-time:timestamp-year day))))))

(defun trip-departure-universal-time (trip)
  "Return the CL universal-time at which TRIP departs today, or NIL.
Combines today's date with TRIP-DEPARTURE's HH:MM (12h format)."
  (today-universal-time (trip-departure trip)))

(defun trip-return-universal-time (trip)
  "Return the CL universal-time at which TRIP's return leg leaves today, or
NIL.  Combines today's date with TRIP-RETURN-TIME's HH:MM (12h format), read
as a return after TRIP-DEPARTURE (SHEET-CLOCK)."
  (today-universal-time (trip-return-time trip) (trip-departure trip)))

(defparameter *month-regex*
  (format nil "(?:~{~a~^|~})[a-z]*\\.?"
          (mapcar (lambda (name) (string-downcase (subseq name 0 3))) *month-names*))
  "Regex fragment matching an English month name or abbreviation: \"Sep\",
\"Sept\", \"Sept.\" and \"September\" all match.  Use it case-insensitively.")

(defparameter *day-regex* "\\d{1,2}(?:st|nd|rd|th)?"
  "Regex fragment matching a day of the month: \"5\", \"19\", \"22nd\".")

(defun normalize-dashes (s)
  "Replace Unicode en and em dashes in S with plain hyphens, so a range whose
hyphen a phone keyboard autocorrected into a dash still reads as a range."
  (substitute #\- (code-char 8212) (substitute #\- (code-char 8211) s)))

(defun phrase-month-word (phrase)
  "Return the first month name or abbreviation written in PHRASE, or NIL."
  (cl-ppcre:scan-to-strings (format nil "(?i)\\b~a" *month-regex*) phrase))

(defun carry-month (start end)
  "Return END qualified by START's month when END names nothing but a day, so
the far end of \"Sept 19 - 22\" reads as \"Sept 22\" instead of a bare \"22\",
which PARSE-DAY cannot place.  END is returned unchanged otherwise."
  (let ((month (and (cl-ppcre:scan (format nil "^\\s*~a\\s*$" *day-regex*) end)
                    (phrase-month-word start))))
    (if month
        (format nil "~a ~a" month (string-trim " " end))
        end)))

(defun split-compact-range (phrase)
  "Split a date range hyphenated without spaces -- \"Sept 19-22\", \"19-22
Sept\", \"Mar 30-Apr 5\" -- into (values START END), the shape the sheet's own
tab names use.  A month named on one side is carried to the side that omits it,
so both halves come back as a full date.  Returns NIL unless PHRASE is exactly
such a range and names a month: a bare \"8-10\" reads as a pair of times far
more often than as a pair of dates, so it is left alone."
  (cl-ppcre:register-groups-bind (lead-month d1 mid-month d2 trail-month)
      ((format nil "(?i)^\\s*(~a)?\\s*(~a)\\s*-\\s*(~a)?\\s*(~a)\\s*(~a)?\\s*$"
               *month-regex* *day-regex* *month-regex* *day-regex* *month-regex*)
       phrase)
    (let ((start-month (or lead-month trail-month mid-month)))
      (when start-month
        (values (format nil "~a ~a" start-month d1)
                (format nil "~a ~a" (or mid-month start-month) d2))))))

(defun split-range-phrase (phrase)
  "Split PHRASE on ' to ', ' through ', ' thru ', ' until ', ' till ', ' and ',
   ' & ' or ' - ' into (values start end); failing that, on the bare hyphen of a
   compact date range (\"Sept 19-22\", \"Mar 30-Apr 5\") the way the sheet's own
   tab names are written.
   A month named on only one side carries over to the other, so \"Sept 19-22\"
   and \"Sept 19 - 22\" both end on September 22.
   Returns (values phrase phrase) when no separator is found (a single day or
   period such as \"today\" or \"next week\")."
  (let* ((trimmed (normalize-dashes (string-trim " " phrase)))
         (pattern "(?i)\\s+(?:to|through|thru|until|till|and|&|-)\\s+")
         (parts (cl-ppcre:split pattern trimmed :limit 2)))
    (if (= (length parts) 2)
        (let ((start (string-trim " " (first parts)))
              (end (string-trim " " (second parts))))
          (values start (carry-month start end)))
        (multiple-value-bind (start end) (split-compact-range trimmed)
          (if start
              (values start end)
              (values trimmed trimmed))))))

(defun period-phrase-range (phrase &key year)
  "Return (values START END), dates, when PHRASE names a week, weekend or
month; NIL otherwise.  Weeks run Monday to Sunday like the sheet's tabs.
  \"this week\", \"the week\", \"the whole week\", \"all week\", \"week\"
                                        -> this Monday to this Sunday
  \"next week\", \"the coming week\", \"all of next week\"
                                        -> next Monday to next Sunday
  \"last week\", \"the previous week\"  -> last Monday to last Sunday
  \"the weekend\", \"this weekend\", \"next weekend\"
                                        -> that week's Saturday and Sunday
  \"this month\", \"next month\", \"last month\" and the like
                                        -> that month's first to last day
  \"May\", \"all of May\", \"May 2027\"   -> May 1 to May 31, in YEAR unless
                                           the phrase gives one, or, with
                                           neither, in the year that puts
                                           it nearest today
  \"the rest of the week\", \"the rest of the month\", \"the rest of May\"
                                        -> today to the period's last day,
                                           when today falls in it
Filler (\"the\", \"all\", \"of\", \"whole\", \"entire\", \"full\", a trailing
\"long\") is ignored, so \"the whole of next week\" and \"all week long\" read
as expected."
  (let* ((words (cl-ppcre:split "\\s+" (string-downcase (string-trim " " phrase))))
         (rest-p (member "rest" words :test #'string=))
         (words (remove-if (lambda (w)
                             (member w '("the" "of" "all" "whole" "entire" "full"
                                         "long" "rest")
                                     :test #'string=))
                           words))
         (noun (car (last words)))
         (which (if (= (length words) 2) (first words) "this"))
         (shift (cond ((member which '("next" "coming" "upcoming" "following")
                               :test #'string=)
                       1)
                      ((member which '("last" "previous" "past") :test #'string=)
                       -1)
                      ((string= which "this") 0)))
         (named-month (and words (month-number (first words))))
         (named-year (and named-month (= (length words) 2)
                          (cl-ppcre:scan "^\\d{4}$" (second words))
                          (parse-integer (second words))))
         (today (today)))
    (flet ((whole-month (first-day)
             (values first-day
                     (local-time:timestamp+
                      first-day
                      (1- (local-time:days-in-month (local-time:timestamp-month first-day)
                                                    (local-time:timestamp-year first-day)))
                      :day))))
      (multiple-value-bind (start end)
          (cond
            ((and named-month (or (null (rest words)) named-year))
             (flet ((month-in (year)
                      (whole-month
                       (local-time:encode-timestamp 0 0 0 0 1 named-month year))))
               (if (or named-year year)
                   (month-in (or named-year year))
                   (nearest-dates #'month-in))))
            ((not (and (<= 1 (length words) 2) shift)) nil)
            ((string= noun "month")
             (whole-month (local-time:timestamp+
                           (local-time:timestamp-minimize-part today :day) shift :month)))
            ((member noun '("week" "weekend") :test #'string=)
             (let ((monday (local-time:timestamp+
                            today
                            (- (* 7 shift) (monday-index today))
                            :day)))
               (values (if (string= noun "weekend")
                           (local-time:timestamp+ monday 5 :day)
                           monday)
                       (local-time:timestamp+ monday 6 :day)))))
        (when start
          (values (if (and rest-p
                           (local-time:timestamp< start today)
                           (local-time:timestamp<= today end))
                      today
                      start)
                  end))))))

(defun phrase-date-range (phrase &key year)
  "Resolve a date PHRASE to (values START END), the first and last day it
covers.  A week, weekend or month (\"next week\", \"the weekend\", \"this
month\", \"May\") covers all its days (PERIOD-PHRASE-RANGE); anything else is
a single day as a booking reads it (PARSE-DAY): \"today\", \"Saturday\",
\"Apr 20\", \"4/22\", \"in 3 days\".  A month or a date without a year is
YEAR's, or, without YEAR, the one nearest today.  Returns NIL when PHRASE is
neither."
  (multiple-value-bind (start end) (period-phrase-range phrase :year year)
    (if start
        (values start end)
        (let ((day (parse-day phrase :year year)))
          (when day
            (values day day))))))

(defun range-phrase-dates (range-phrase)
  "The first and last day of RANGE-PHRASE, a single day or period or two of
them joined (SPLIT-RANGE-PHRASE, PHRASE-DATE-RANGE), or NIL when it cannot be
read.  Dates in it without a year are given the one that puts the whole range
nearest today (NEAREST-DATES), of those in which it runs forwards; an end in
an earlier month than the start is in the year after it: \"Dec 28 to Jan 3\".
A range that runs backwards in every year (\"Apr 26 to Apr 20\") is read the
other way round."
  (multiple-value-bind (start-phrase end-phrase) (split-range-phrase range-phrase)
    (labels ((end-from (start year)
               ;; The days of END-PHRASE, for a range from START, a day of YEAR.
               (multiple-value-bind (first last) (phrase-date-range end-phrase :year year)
                 (if (and first
                          (local-time:timestamp< first start)
                          (< (local-time:timestamp-month first)
                             (local-time:timestamp-month start)))
                     (phrase-date-range end-phrase :year (1+ year))
                     (values first last))))
             (range (backwards-p)
               (nearest-dates
                (lambda (year)
                  (multiple-value-bind (s1 e1) (phrase-date-range start-phrase :year year)
                    (multiple-value-bind (s2 e2) (and s1 (end-from s1 year))
                      (cond ((null s2) nil)
                            ((local-time:timestamp<= s1 s2)
                             (values s1 (local-time:timestamp-maximum e1 e2)))
                            (backwards-p
                             (values s2 (local-time:timestamp-maximum e1 e2))))))))))
      (multiple-value-bind (start end) (range nil)
        (if start
            (values start end)
            (range t))))))

(defun find-week-sheets-in-range (start-key end-key)
  "Return the sheet names from WEEK-SHEETS whose date range overlaps [START-KEY, END-KEY]."
  (loop for name in (week-sheets)
        append (multiple-value-bind (ws we) (parse-week-range name)
                 (when (and ws we (<= ws end-key) (>= we start-key))
                   (list name)))))

(defun short-date (day)
  "DAY, a LOCAL-TIME timestamp, as \"Mon Apr 20\"."
  (format nil "~a ~a ~D"
          (subseq (aref local-time:+day-names+ (local-time:timestamp-day-of-week day)) 0 3)
          (subseq (nth (1- (local-time:timestamp-month day)) *month-names*) 0 3)
          (local-time:timestamp-day day)))

(defun format-short-date (day-str)
  "Reformat a TRIP-DAY string like \"Monday April 20\" as \"Mon Apr 20\".
   Falls back to DAY-STR unchanged if it does not read as a day."
  (let ((day (parse-day day-str)))
    (if day (short-date day) day-str)))

(defun relative-day (key)
  "\"Today\" or \"Tomorrow\" for KEY, a DATE-KEY, or NIL for another day."
  (let ((today (today)))
    (cond ((eql key (date-key today)) "Today")
          ((eql key (date-key (local-time:timestamp+ today 1 :day))) "Tomorrow"))))

(defun day-label (trip)
  "The heading of TRIP's day in a schedule list: \"Tue Apr 21\", or \"Today ·
Tue Apr 21\" and \"Tomorrow · Wed Apr 22\"; the sheet's own label when the
trip has no date."
  (let ((date (trip-date trip)))
    (if date
        (format nil "~@[~a · ~]~a" (relative-day date) (short-date (key-date date)))
        (trip-day trip))))

(defun vehicle-priority (vehicle)
  "Return a sort key for VEHICLE based on position in *vehicles* (lower = higher priority)."
  (or (position vehicle *vehicles* :key #'first) 999))

(defun departure-minutes (time-str)
  "Convert a 12h TIME-STR like \"8:35 am\" to minutes-since-midnight. 0 on failure.
   Sorting a day's rows wants a number for every row; SHEET-CLOCK is the one
   to use where an unreadable time must not pass for midnight."
  (or (sheet-clock time-str) 0))

(defun booked-trip-p (trip)
  "Return T if TRIP has any booking data (destination or departure time)."
  (or (non-blank-p (trip-destination trip))
      (non-blank-p (trip-departure trip))))

(defun plain-clock (cell)
  "Minutes since midnight for CELL, a time cell of the sheet, when it is a
time of day as a whole and not one that could be the morning or the evening
\(PARSE-CLOCK: \"9:30\"), or NIL.  Such a time is shown the list's way; any
other cell is shown as written, marks and notes and all (\"*12:30 pm\",
\"after reception\")."
  (multiple-value-bind (minutes either) (parse-clock cell)
    (and minutes (not either) minutes)))

(defun clock-parts (minutes)
  "MINUTES since midnight as two strings, the clock and the half of the day:
\"8:35\" and \"am\", or \"8\" and \"am\" on the hour."
  (multiple-value-bind (hour minute) (floor (mod minutes 1440) 60)
    (values (format nil "~D~:[~;:~2,'0D~]"
                    (if (zerop (mod hour 12)) 12 (mod hour 12)) (plusp minute) minute)
            (if (< hour 12) "am" "pm"))))

(defun clock-text (cell)
  "CELL, a time cell of the sheet, as a schedule list shows it: a plain time
of day (PLAIN-CLOCK) as \"8:35 am\" or \"11 am\", anything else as written."
  (let ((minutes (plain-clock cell)))
    (if minutes
        (multiple-value-bind (clock half) (clock-parts minutes)
          (format nil "~a ~a" clock half))
        cell)))

(defun trip-times (trip)
  "TRIP's times as a schedule list shows them (CLOCK-TEXT): \"8:35–10:30 am\"
when both are plain times of day (PLAIN-CLOCK) in the same half of the day,
the return after the departure; \"11 am – 12 pm\" or \"1 pm – after
reception\" for two others; \"8 am\" or \"back 5 pm\" for one, and \"no
time\" for none."
  (let* ((departure (trip-departure trip))
         (return-time (trip-return-time trip))
         (leaves (plain-clock departure))
         (back (plain-clock return-time)))
    (cond ((and leaves back (< leaves back) (eq (< leaves 720) (< back 720)))
           (multiple-value-bind (from half) (clock-parts leaves)
             (format nil "~a–~a ~a" from (clock-parts back) half)))
          ((and (non-blank-p departure) (non-blank-p return-time))
           (format nil "~a – ~a" (clock-text departure) (clock-text return-time)))
          ((non-blank-p departure) (clock-text departure))
          ((non-blank-p return-time) (format nil "back ~a" (clock-text return-time)))
          (t "no time"))))

(defun trip-over-p (trip)
  "True when TRIP is over: its day is before today, or it is today and the
time it is back -- its return, or its departure when it has none -- has
passed (SHEET-CLOCK, as the reminders read it).  A trip whose last time
cannot be read is not taken to be over."
  (let ((key (trip-date trip))
        (today (date-key (today))))
    (cond ((null key) nil)
          ((/= key today) (< key today))
          (t (let* ((departure (trip-departure trip))
                    (return-time (trip-return-time trip))
                    (back (cond ((non-blank-p return-time) (sheet-clock return-time departure))
                                ((non-blank-p departure) (sheet-clock departure))))
                    (now (or *now* (local-time:now))))
               (and back
                    (< back (+ (* 60 (local-time:timestamp-hour now))
                               (local-time:timestamp-minute now)))))))))

(defun format-schedule-list (trips &key (strike t))
  "Render TRIPS as Slack mrkdwn that reads on a phone, where the rows of a
fixed-width table are wider than the screen and wrap.  Each day is a bold
heading (DAY-LABEL); under it each trip is a bullet -- its times in bold
\(TRIP-TIMES), then the destination and the vehicle -- and, on the line below,
its passengers, the driver first and in bold, with a blank line after every
trip:

  *Today · Tue Sep 8*
  • ~8:35–10:30 am · SHMS · DGH~
        MM, DM

  • *1–3 pm* · Bank · LGH
        *DM*

The passengers are listed once when the same people go and come back, and as
\"out: ... · back: ...\" when they differ, each leg's driver in bold.  A trip
that is over (TRIP-OVER-P) is struck through, nothing in it bold, unless
STRIKE is NIL.  Nothing is shortened: a long note wraps.  TRIPS must already
be ordered by day.  MESSAGE-CHUNKS splits a long list at the blank line
before a heading."
  (with-output-to-string (out)
    (let ((previous nil)
          (first t))
      (dolist (tr trips)
        (unless first (terpri out))
        (let ((label (day-label tr)))
          (unless (equal label previous)
            (format out "*~a*~%" label)
            (setf previous label)))
        (setf first nil)
        (let ((over (and strike (trip-over-p tr)))
              (destination (trip-destination tr))
              (going (trip-dep-passengers tr))
              (coming (trip-ret-passengers tr)))
          (flet ((people (initials)
                   (cond ((null initials) "—")
                         (over (format nil "~{~a~^, ~}" initials))
                         (t (format nil "*~a*~{, ~a~}" (first initials) (rest initials))))))
            (format out (if over "• ~~~a~@[ · ~a~] · ~a~~~%" "• *~a*~@[ · ~a~] · ~a~%")
                    (trip-times tr)
                    (and (non-blank-p destination) destination)
                    (string-upcase (symbol-name (trip-vehicle tr))))
            (cond ((not (equal going coming))
                   (format out "      out: ~a · back: ~a~%" (people going) (people coming)))
                  (going
                   (format out "      ~a~%" (people going))))))))))

(defun schedule-order (a b)
  "True when trip A comes before trip B in a schedule table: by day, then
departure time, then vehicle priority.  A trip without a date sorts first."
  (let ((ka (or (trip-date a) 0))
        (kb (or (trip-date b) 0)))
    (cond ((< ka kb) t)
          ((> ka kb) nil)
          (t (let ((da (departure-minutes (trip-departure a)))
                   (db (departure-minutes (trip-departure b))))
               (cond ((< da db) t)
                     ((> da db) nil)
                     (t (< (vehicle-priority (trip-vehicle a))
                           (vehicle-priority (trip-vehicle b))))))))))

(defun view-schedule (&optional (range-phrase "today"))
  "Display booked trips over a natural-language date range, as the list of
   FORMAT-SCHEDULE-LIST (Slack mrkdwn, a few short lines a trip).
   RANGE-PHRASE may be a single day or period (\"today\", \"tomorrow\", \"Apr 20\",
   \"in 3 days\", \"this week\", \"the whole week\", \"the rest of the week\",
   \"next week\", \"the weekend\", \"this month\", \"May\") for that window, or two of them joined by 'to',
   'through', 'and', '&' or '-' (\"today to next Friday\", \"this week and next
   week\", \"Apr 20 through Apr 26\") for the window spanning both.  A range may
   also be written the compact way the sheet's tabs are (\"Sept 19-22\",
   \"Mar 30-Apr 5\").  Defaults to \"today\".  Returns the rendered string and
   also prints it."
  (multiple-value-bind (start end) (range-phrase-dates range-phrase)
    (unless start
      (error "Could not parse date range: ~a" range-phrase))
    (let* ((start-key (date-key start))
           (end-key (date-key end))
           (one-day (= start-key end-key))
           (start-label (short-date start))
           (end-label (short-date end))
           (sheets (find-week-sheets-in-range start-key end-key)))
      (flet ((in-range-p (tr)
               (let ((date (trip-date tr)))
                 (and date (<= start-key date end-key) (booked-trip-p tr)))))
        (let* ((trips (sort (remove-if-not #'in-range-p (mapcan #'sheet-trips sheets))
                            #'schedule-order))
               (out (cond ((null sheets)
                           (format nil "No schedule sheet covers ~a~:[ to ~a~;~*~].~%"
                                   start-label one-day end-label))
                          ((and (null trips) one-day)
                           (let ((relative (relative-day start-key)))
                             (format nil "Nothing is booked ~:[on ~a~;~:*~(~a~) (~a)~].~%"
                                     relative start-label)))
                          ((null trips)
                           (format nil "Nothing is booked from ~a to ~a.~%"
                                   start-label end-label))
                          (t (format-schedule-list trips)))))
          (write-string out)
          out)))))

(defun proposal-day-view (proposal)
  "The trips already booked on PROPOSAL's day, in the schedule it was decided
against, listed as VIEW-SCHEDULE lists them (FORMAT-SCHEDULE-LIST), or NIL
when none is."
  (let ((booked (remove-if-not #'booked-trip-p
                               (find-trips (proposal-trips proposal)
                                           :date (proposal-date proposal)))))
    (when booked
      (format-schedule-list (sort booked #'schedule-order)))))

(defun proposal-trip-view (proposal)
  "PROPOSAL's trip as it will read once written, listed as VIEW-SCHEDULE
lists one (FORMAT-SCHEDULE-LIST), but never struck through: a trip booked
after it took place is not one cancelled."
  (format-schedule-list (list (proposal-trip proposal)) :strike nil))

(defun proposal-clash-checked-p (proposal)
  "True when PROPOSAL's times could be read as a window, so that it was
checked for clashes with the vans and passengers already out that day.  The
checks are skipped for times that cannot be (BOOKING-OBSTACLE), which the
asker should hear before saying yes."
  (and (trip-window (proposal-trip proposal)) t))

(defun date-range-phrase-p (phrase)
  "True when PHRASE is a date range VIEW-SCHEDULE can read: a single day or
period (\"today\", \"the weekend\", \"Sept 12\") or two of them joined the way
SPLIT-RANGE-PHRASE splits them (\"Sept 19 to Sept 22\").  A phrase PARSE-DAY
cannot read, or that signals while being read, gives NIL rather than an
error, so `/view` can answer a phrase it cannot read with examples rather
than with VIEW-SCHEDULE's error."
  (and (stringp phrase)
       (plusp (length (string-trim " " phrase)))
       (ignore-errors
        (and (range-phrase-dates phrase) t))))

;;; The spreadsheet, through the Apps Script web app in van-booking.gs

(defun apps-script-reply (json what)
  "JSON, the web app's parsed reply about WHAT, unless it reports an error."
  (when (and (hash-table-p json) (gethash "error" json))
    (error "The van schedule's Apps Script could not ~a: ~a" what (gethash "error" json)))
  json)

(defun apps-script-get (what action &rest parameters)
  "The parsed reply about WHAT (as for APPS-SCRIPT-REPLY) of the web app's
doGet to ACTION, with PARAMETERS, a list of alternating query parameter names
and values."
  (let ((query (list* (cons "action" action)
                      (cons "spreadsheetId" *spreadsheet-id*)
                      (loop for (name value) on parameters by #'cddr
                            collect (cons name value)))))
    (apps-script-reply
     (com.inuoe.jzon:parse (http-request *apps-script-url* :parameters query))
     what)))

(defun sheet-tabs ()
  "Return the names of the spreadsheet's tabs, in tab order."
  (coerce (apps-script-get "list the spreadsheet's tabs" "tabs") 'list))

(defun read-sheet (sheet-name)
  "Return every row of the tab SHEET-NAME as a list of cell strings, as the
sheet displays them.  Empty rows are kept, so the Nth row returned is row N
of the sheet; PARSE-SCHEDULE relies on that to know which rows a booking is
written to."
  (map 'list (lambda (row) (coerce row 'list))
       (apps-script-get (format nil "read the tab ~a" sheet-name)
                        "values" "sheet" sheet-name)))

(defun apps-script-secret ()
  "The secret every write to the web app carries: the environment variable
VAN_SCHEDULE_SECRET, which must equal the web app's script property of that
name.  Reads carry none, since the spreadsheet is public to view."
  (or (uiop:getenvp "VAN_SCHEDULE_SECRET")
      (error "VAN_SCHEDULE_SECRET is not set, so the van schedule cannot be written.")))

(defun write-range (range values &key sheet-name)
  "Write VALUES, a list of rows, to RANGE (of the tab SHEET-NAME when given)
through the web app's doPost."
  (let* ((qualified-range (if sheet-name
                              (format nil "~a!~a" sheet-name range)
                              range))
         (args (alexandria:plist-hash-table
                (list "range" qualified-range "valueInputOption" "USER_ENTERED") :test #'equal))
         (body-obj (alexandria:plist-hash-table
                    (list "values" (map 'vector (lambda (row) (coerce row 'vector)) values))
                    :test #'equal))
         (root (alexandria:plist-hash-table
                (list "secret" (apps-script-secret) "arguments" args "body" body-obj)
                :test #'equal))
         (payload (com.inuoe.jzon:stringify root))
         (url (format nil "~a?spreadsheetId=~a" *apps-script-url* *spreadsheet-id*)))
    ;; A web app answers a POST with a redirect to its reply.
    (multiple-value-bind (body status headers)
        (http-request url
                      :method :post
                      :content payload
                      :content-type "application/json"
                      :redirect nil)
      (declare (ignore body))
      (let ((location (cdr (assoc :location headers))))
        (unless location
          (error "Expected redirect from Apps Script, got status ~a" status))
        (apps-script-reply (com.inuoe.jzon:parse (http-request location))
                           (format nil "write ~a" qualified-range))))))
