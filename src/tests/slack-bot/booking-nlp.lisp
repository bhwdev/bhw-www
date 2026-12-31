;;;; SPDX-FileCopyrightText: 2026  Ben H. W.<foss@bhw.name>
;;;; SPDX-License-Identifier: AGPL-3.0-or-later

(uiop:define-package #:bhw/tests/slack-bot/booking-nlp
  (:use #:common-lisp)
  (:import-from #:cl-falsify #:defsuite #:deftest #:defexperiment #:expect #:expect-equal
                #:with-factors #:integers #:booleans)
  (:local-nicknames (#:bn #:bhw/slack-bot/booking-nlp)
                    (#:nlp #:bhw/slack-bot/nlp))
  (:import-from #:local-time)
  (:documentation
   "Tests for bhw/slack-bot/booking-nlp.

*BOOKING-CORPUS* is the regression corpus: every phrasing the old regex
parser was tested with, plus free-form sentences the new pipeline must
handle.  Add a line there whenever a user's message is misread."))

(in-package #:bhw/tests/slack-bot/booking-nlp)

(defsuite booking-nlp)

;;; --- Helpers ---

(defun day-string (phrase)
  "Lowercased sheet-format day (\"saturday september 5\") for a relative
PHRASE such as \"tomorrow\", computed at check time."
  (string-downcase (bn:format-booking-day (bn:parse-day phrase))))

(defun month-day-string (month-day)
  "Lowercased sheet-format day for MONTH-DAY (\"April 11\") nearest today."
  (day-string month-day))

(defun request-day (req)
  (let ((day (bn:booking-request-day req)))
    (and day (string-downcase day))))

(defun check-request (text req expected)
  "Assert each KEY VALUE pair of the EXPECTED plist against REQ."
  (loop for (key value) on expected by #'cddr
        do (ecase key
             (:destination
              (expect (equal value (bn:booking-request-destination req)) (format nil "~s: destination" text)))
             (:day-like
              (expect (equal (day-string value) (request-day req)) (format nil "~s: day" text)))
             (:day-md
              (expect (equal (month-day-string value) (request-day req)) (format nil "~s: day" text)))
             (:day-contains
              (expect (and (request-day req) (search value (request-day req))) (format nil "~s: day ~s contains ~s" text (request-day req) value)))
             (:passengers
              (expect (equal value (bn:booking-request-passengers req)) (format nil "~s: passengers" text)))
             (:dep-time
              (expect (equal value (bn:booking-request-dep-time req)) (format nil "~s: departure" text)))
             (:ret-time
              (expect (equal value (bn:booking-request-ret-time req)) (format nil "~s: return" text)))
             (:vehicle
              (expect (eq value (bn:booking-request-vehicle req)) (format nil "~s: vehicle" text)))
             (:missing
              (expect (equal value (bn:booking-request-missing req)) (format nil "~s: missing" text)))
             (:missing-includes
              (expect (subsetp value (bn:booking-request-missing req)) (format nil "~s: missing ~s includes ~s" text (bn:booking-request-missing req) value))))))

;;; --- Regression corpus ---

(defparameter *legacy-corpus*
  '(;; canonical sentences
    ("I want to book a van for swimming next week Tuesday for CG and BW at seven PM to nine PM"
     :destination "swimming" :day-contains "tuesday" :passengers ("CG" "BW")
     :dep-time "7:00 pm" :ret-time "9:00 pm" :missing nil)
    ("book for pool tomorrow for MM at 8 am to 10 am"
     :destination "pool" :day-like "tomorrow" :passengers ("MM")
     :dep-time "8:00 am" :ret-time "10:00 am" :missing nil)
    ("for the pool next Friday for BW at 9 am to 11 am"
     :destination "pool" :day-contains "friday" :passengers ("BW")
     :dep-time "9:00 am" :ret-time "11:00 am" :missing nil)
    ("no structure here"
     :missing (:destination :day :passengers :dep-time :ret-time))
    ;; order-agnostic components; no day now means "day missing"
    ("book a van for a haircut from 12:30pm to 2:30pm for GG."
     :destination "haircut" :passengers ("GG") :dep-time "12:30 pm" :ret-time "2:30 pm"
     :vehicle nil :missing (:day))
    ("for CG and BW for swimming at 7 pm to 9 pm"
     :destination "swimming" :passengers ("CG" "BW") :dep-time "7:00 pm" :ret-time "9:00 pm"
     :missing (:day))
    ("from 12:30pm to 2:30pm for a haircut for GG"
     :destination "haircut" :passengers ("GG") :dep-time "12:30 pm" :ret-time "2:30 pm"
     :missing (:day))
    ("from 8 am to 10 am for MM for pool"
     :destination "pool" :passengers ("MM") :dep-time "8:00 am" :ret-time "10:00 am"
     :missing (:day))
    ("tomorrow for swimming for CG at 7 pm to 9 pm"
     :destination "swimming" :day-like "tomorrow" :passengers ("CG") :missing nil)
    ("for swimming for CG at 7 pm to 9 pm tomorrow"
     :destination "swimming" :day-like "tomorrow" :passengers ("CG") :missing nil)
    ("for swimming tomorrow for CG at 7 pm to 9 pm"
     :destination "swimming" :day-like "tomorrow" :passengers ("CG") :missing nil)
    ("for pool for MM at 8 am to 10 am"
     :destination "pool" :passengers ("MM") :vehicle nil :missing (:day))
    ("for pool for MM at 8 am to 10 am."
     :destination "pool" :passengers ("MM") :ret-time "10:00 am" :missing (:day))
    ("from 8 am to 10 am for MM, DM and CG for pool tomorrow"
     :destination "pool" :day-like "tomorrow" :passengers ("MM" "DM" "CG")
     :dep-time "8:00 am" :ret-time "10:00 am" :missing nil)
    ;; preambles
    ("I need to book the van for swimming tomorrow for CG at 8 am to 10 am"
     :destination "swimming" :day-like "tomorrow" :passengers ("CG")
     :dep-time "8:00 am" :ret-time "10:00 am" :missing nil)
    ("can you book a van for swimming tomorrow for CG at 8 am to 10 am"
     :destination "swimming" :passengers ("CG") :missing nil)
    ("please reserve the van for swimming tomorrow for CG at 8 am to 10 am"
     :destination "swimming" :passengers ("CG") :missing nil)
    ("I'd like to schedule a van for swimming tomorrow for CG at 8 am to 10 am"
     :destination "swimming" :passengers ("CG") :missing nil)
    ("could you please book the van for swimming tomorrow for CG at 8 am to 10 am"
     :destination "swimming" :passengers ("CG") :missing nil)
    ("I want to get the van for swimming tomorrow for CG at 8 am to 10 am"
     :destination "swimming" :passengers ("CG") :missing nil)
    ("book for swimming tomorrow for CG at 8 am to 10 am"
     :destination "swimming" :passengers ("CG") :missing nil)
    ;; departure-time introducers
    ("for swimming tomorrow for CG from seven PM to nine PM"
     :destination "swimming" :dep-time "7:00 pm" :ret-time "9:00 pm" :missing nil)
    ("for pool tomorrow for MM starting at 8 am to 10 am"
     :destination "pool" :dep-time "8:00 am" :ret-time "10:00 am" :missing nil)
    ("for pool tomorrow for MM starting 8 am to 10 am"
     :dep-time "8:00 am" :ret-time "10:00 am" :missing nil)
    ("for pool tomorrow for MM departing 8 am to 10 am"
     :dep-time "8:00 am" :ret-time "10:00 am" :missing nil)
    ("for pool tomorrow for MM leaving at 8 am to 10 am"
     :dep-time "8:00 am" :ret-time "10:00 am" :missing nil)
    ("for pool tomorrow for MM leaving 8 am to 10 am"
     :dep-time "8:00 am" :ret-time "10:00 am" :missing nil)
    ("for pool tomorrow for MM beginning at 8 am to 10 am"
     :dep-time "8:00 am" :ret-time "10:00 am" :missing nil)
    ("for pool tomorrow for MM going at 8 am to 10 am"
     :destination "pool" :dep-time "8:00 am" :ret-time "10:00 am" :missing nil)
    ("for pool tomorrow for MM picking up at 8 am to 10 am"
     :dep-time "8:00 am" :ret-time "10:00 am" :missing nil)
    ("for pool tomorrow for MM pickup at 8 am to 10 am"
     :dep-time "8:00 am" :ret-time "10:00 am" :missing nil)
    ;; return-time introducers
    ("for pool tomorrow for MM at 8 am until 10 am"
     :dep-time "8:00 am" :ret-time "10:00 am" :missing nil)
    ("for pool tomorrow for MM at 8 am till 10 am"
     :dep-time "8:00 am" :ret-time "10:00 am" :missing nil)
    ("for pool tomorrow for MM at 8 am through 10 am"
     :dep-time "8:00 am" :ret-time "10:00 am" :missing nil)
    ("for pool tomorrow for MM at 8 am returning at 10 am"
     :dep-time "8:00 am" :ret-time "10:00 am" :missing nil)
    ("for pool tomorrow for MM at 8 am returning by 10 am"
     :dep-time "8:00 am" :ret-time "10:00 am" :missing nil)
    ("for pool tomorrow for MM at 8 am ending at 10 am"
     :dep-time "8:00 am" :ret-time "10:00 am" :missing nil)
    ("for pool tomorrow for MM at 8 am back by 10 am"
     :destination "pool" :dep-time "8:00 am" :ret-time "10:00 am" :missing nil)
    ("for pool tomorrow for MM at 8 am back at 10 am"
     :dep-time "8:00 am" :ret-time "10:00 am" :missing nil)
    ("for pool tomorrow for MM at 8 am dropping off at 10 am"
     :dep-time "8:00 am" :ret-time "10:00 am" :missing nil)
    ("for pool tomorrow for MM at 8 am dropoff at 10 am"
     :dep-time "8:00 am" :ret-time "10:00 am" :missing nil)
    ("for pool tomorrow for MM at 8 am arrive by 10 am"
     :dep-time "8:00 am" :ret-time "10:00 am" :missing nil)
    ("for pool tomorrow for MM at 8 am arrive at 10 am"
     :dep-time "8:00 am" :ret-time "10:00 am" :missing nil)
    ("for pool tomorrow for MM at 8 am be back by 10 am"
     :dep-time "8:00 am" :ret-time "10:00 am" :missing nil)
    ("for pool tomorrow for MM at 8 am get back by 10 am"
     :dep-time "8:00 am" :ret-time "10:00 am" :missing nil)
    ("for pool tomorrow for MM at 8 am return by 10 am"
     :dep-time "8:00 am" :ret-time "10:00 am" :missing nil)
    ("for pool tomorrow for MM at 8 am done by 10 am"
     :dep-time "8:00 am" :ret-time "10:00 am" :missing nil)
    ("for pool tomorrow for MM at 8 am finished by 10 am"
     :dep-time "8:00 am" :ret-time "10:00 am" :missing nil)
    ("for pool tomorrow for MM leaving 8 am be back by 10 am"
     :destination "pool" :dep-time "8:00 am" :ret-time "10:00 am" :missing nil)
    ("for pool tomorrow for MM leaving 8 am until 10 am"
     :dep-time "8:00 am" :ret-time "10:00 am" :missing nil)
    ("for pool tomorrow for MM starting at 8 am till 10 am"
     :dep-time "8:00 am" :ret-time "10:00 am" :missing nil)
    ;; passenger introducers
    ("for swimming tomorrow with CG at 8 am to 10 am"
     :destination "swimming" :passengers ("CG") :dep-time "8:00 am" :missing nil)
    ("for swimming tomorrow carrying CG at 8 am to 10 am"
     :destination "swimming" :passengers ("CG") :missing nil)
    ("for swimming tomorrow taking CG at 8 am to 10 am"
     :destination "swimming" :passengers ("CG") :missing nil)
    ("for swimming tomorrow bringing CG at 8 am to 10 am"
     :destination "swimming" :passengers ("CG") :missing nil)
    ("for swimming tomorrow passengers CG at 8 am to 10 am"
     :destination "swimming" :passengers ("CG") :missing nil)
    ("book for swimming tomorrow taking CG from 8 am to 10 am"
     :destination "swimming" :passengers ("CG") :dep-time "8:00 am" :ret-time "10:00 am"
     :missing nil)
    ;; destination introducers
    ("going to swimming tomorrow for CG at 8 am to 10 am"
     :destination "swimming" :passengers ("CG") :missing nil)
    ("headed to the pool tomorrow for CG at 8 am to 10 am"
     :destination "pool" :passengers ("CG") :missing nil)
    ("heading to the pool tomorrow for CG at 8 am to 10 am"
     :destination "pool" :passengers ("CG") :missing nil)
    ("driving to the store tomorrow for CG at 8 am to 10 am"
     :destination "store" :passengers ("CG") :missing nil)
    ;; bare time ranges
    ("for swimming tomorrow for CG 8am to 10am"
     :destination "swimming" :passengers ("CG") :dep-time "8:00 am" :ret-time "10:00 am"
     :missing nil)
    ("for pool for MM 7 pm to 9 pm"
     :destination "pool" :passengers ("MM") :dep-time "7:00 pm" :ret-time "9:00 pm"
     :missing (:day))
    ("book a van for swimming tomorrow for CG 8am to 3pm"
     :destination "swimming" :passengers ("CG") :dep-time "8:00 am" :ret-time "3:00 pm"
     :missing nil)
    ;; vehicle preference
    ("for swimming tomorrow for CG at 8 am to 10 am take the DGH"
     :destination "swimming" :passengers ("CG") :vehicle :dgh :missing nil)
    ("use the LGH for pool for MM at 8 am to 10 am"
     :destination "pool" :vehicle :lgh :missing (:day))
    ("for pool for MM at 8 am to 10 am prefer the Chevy"
     :destination "pool" :vehicle :chevy :missing (:day))
    ("for pool for MM at 8 am to 10 am in the DGH"
     :destination "pool" :vehicle :dgh :missing (:day))
    ("I'd like to reserve the DGH going to swimming tomorrow for CG leaving 8 am be back by 10 am"
     :destination "swimming" :passengers ("CG") :vehicle :dgh
     :dep-time "8:00 am" :ret-time "10:00 am" :missing nil)
    ("book the van for pool tomorrow for MM 8am to 3pm"
     :destination "pool" :passengers ("MM") :vehicle nil
     :dep-time "8:00 am" :ret-time "3:00 pm" :missing nil)
    ;; meridiem spellings
    ("for pool for MM at 9:30 a.m. to 11:30 a.m."
     :dep-time "9:30 am" :ret-time "11:30 am" :missing (:day))
    ("for pool for MM at 9:30 p.m. to 11:30 p.m."
     :dep-time "9:30 pm" :ret-time "11:30 pm" :missing (:day))
    ("for pool for MM at 9:30 a.m to 11:30 a.m"
     :dep-time "9:30 am" :ret-time "11:30 am" :missing (:day))
    ("for pool for MM at 9:30 A.M. to 11:30 A.M."
     :dep-time "9:30 am" :ret-time "11:30 am" :missing (:day))
    ;; month-day phrases (the nearest day of that name)
    ("for BW for April 11th at 9:30 am to 11:30 am for seminary ordination"
     :destination "seminary ordination" :day-md "April 11" :passengers ("BW")
     :dep-time "9:30 am" :ret-time "11:30 am" :missing nil)
    ("for pool for MM for Apr 11 at 8 am to 10 am"
     :destination "pool" :day-md "April 11" :missing nil)
    ("for pool for MM for March 30 at 8 am to 10 am"
     :destination "pool" :day-md "March 30" :missing nil)
    ("Book a van for BW for April 11th from 9:30 a.m. to 11:30 a.m going to seminary ordination."
     :destination "seminary ordination" :day-md "April 11" :passengers ("BW")
     :dep-time "9:30 am" :ret-time "11:30 am" :missing nil)
    ("for CG and BW at seven PM to nine PM going to swimming next week Tuesday"
     :destination "swimming" :day-contains "tuesday" :passengers ("CG" "BW")
     :dep-time "7:00 pm" :ret-time "9:00 pm" :missing nil)
    ;; Three-letter initials.  DMM and FBM are real people on this sheet, and
    ;; DMM in particular contains both DM and MM, who are two others -- the
    ;; ruler must read the whole token and never a substring of it.
    ("book a van for swimming next Tuesday for DMM and CG at 7 pm to 9 pm"
     :destination "swimming" :day-contains "tuesday" :passengers ("DMM" "CG")
     :dep-time "7:00 pm" :ret-time "9:00 pm" :missing nil)
    ("Can DMM and FBM take the DGH to the dentist tomorrow, leaving at 8:30 and back around 11?"
     :destination "dentist" :day-like "tomorrow" :passengers ("DMM" "FBM")
     :vehicle :dgh :dep-time "8:30 am" :ret-time "11:00 am" :missing nil)
    ("add FBM to the SHMS trip on Thursday"
     :destination "SHMS" :day-contains "thursday" :passengers ("FBM")
     :missing (:dep-time :ret-time))
    ("could DMM have a van Monday 6 to 9 for the airport?"
     :destination "airport" :day-contains "monday" :passengers ("DMM")
     :dep-time "6:00 am" :ret-time "9:00 am" :missing nil)
    ;; DM and MM still parse as themselves next to DMM.
    ("book a van for DM, MM and DMM to the pool tomorrow 8 am to 10 am"
     :destination "pool" :day-like "tomorrow" :passengers ("DM" "MM" "DMM")
     :dep-time "8:00 am" :ret-time "10:00 am" :missing nil))
  "Sentences carried over from the regex-era tests, with expectations in the
new parser's terms (no articles in destinations, no default day).")

(defparameter *free-form-corpus*
  '(("Can BW and MM take the DGH to the dentist tomorrow morning, leaving at 8:30 and back around 11?"
     :destination "dentist" :day-like "tomorrow" :passengers ("BW" "MM") :vehicle :dgh
     :dep-time "8:30 am" :ret-time "11:00 am" :missing nil)
    ("Please add GG to the SHMS trip on Thursday"
     :destination "SHMS" :day-contains "thursday" :passengers ("GG")
     :missing (:dep-time :ret-time))
    ("We need the van Friday, going to Saint Marys church for the ordination with MM DM and CG, out at 9 and home by noon"
     :destination "Saint Marys church" :day-contains "friday" :passengers ("MM" "DM" "CG")
     :vehicle nil :dep-time "9:00 am" :ret-time "12:00 pm" :missing nil)
    ("reserve the Chevy for a haircut from 12:30pm to 2:30pm for GG."
     :destination "haircut" :passengers ("GG") :vehicle :chevy
     :dep-time "12:30 pm" :ret-time "2:30 pm" :missing (:day))
    ("The van is needed by CG for the airport on Monday from 6 am to 9 am"
     :destination "airport" :day-contains "monday" :passengers ("CG")
     :dep-time "6:00 am" :ret-time "9:00 am" :missing nil)
    ("Could we get the LGH for a dentist visit tomorrow at 2pm until 4pm for BW?"
     :destination "dentist" :day-like "tomorrow" :passengers ("BW") :vehicle :lgh
     :dep-time "2:00 pm" :ret-time "4:00 pm" :missing nil)
    ("MM and DM to the pool on April 22nd, leaving at 9 a.m. and returning at noon"
     :destination "pool" :day-md "April 22" :passengers ("MM" "DM")
     :dep-time "9:00 am" :ret-time "12:00 pm" :missing nil)
    ("swimming next week Tuesday for CG 7pm-9pm"
     :destination "swimming" :day-contains "tuesday" :passengers ("CG")
     :dep-time "7:00 pm" :ret-time "9:00 pm" :missing nil)
    ("BW to the doctor 4/22 from 8:30 to 10"
     :destination "doctor" :day-md "April 22" :passengers ("BW")
     :dep-time "8:30 am" :ret-time "10:00 am" :missing nil)
    ("CG needs a ride to the airport tomorrow morning, departing 6am, back by midnight"
     :destination "airport" :day-like "tomorrow" :passengers ("CG")
     :dep-time "6:00 am" :ret-time "12:00 am" :missing nil)
    ("add BW to Thursday's SHMS trip"
     :destination "SHMS" :day-contains "thursday" :passengers ("BW")
     :missing (:dep-time :ret-time))
    ("Take the personal car to the store on Saturday for DM 10 am to 11 am"
     :destination "store" :day-contains "saturday" :passengers ("DM") :vehicle :personal
     :dep-time "10:00 am" :ret-time "11:00 am" :missing nil)
    ("hey can you book swimming Tues 7-9pm for CG & BW"
     :destination "swimming" :day-contains "tuesday" :passengers ("CG" "BW")
     :dep-time "7:00 pm" :ret-time "9:00 pm" :missing nil)
    ("for pool tomorrow for MM leaving at 2 back by 5"
     :destination "pool" :dep-time "2:00 pm" :ret-time "5:00 pm" :missing nil)
    ("for pool tomorrow for MM 8 am and 10 am"
     :destination "pool" :dep-time "8:00 am" :ret-time "10:00 am" :missing nil)
    ("book the van for the pool tomorrow for MM 8 am to 10 am"
     :destination "pool" :vehicle nil :missing nil)
    ("use Chevy for pool tomorrow for MM 8 am to 10 am"
     :destination "pool" :vehicle :chevy :missing nil)
    ;; one missing piece at a time
    ("book the van for MM"
     :passengers ("MM") :missing (:destination :day :dep-time :ret-time))
    ("tomorrow at 8 am to 10 am for MM"
     :day-like "tomorrow" :passengers ("MM") :dep-time "8:00 am" :ret-time "10:00 am"
     :missing (:destination))
    ("for pool tomorrow at 8 am to 10 am"
     :destination "pool" :missing (:passengers))
    ("for pool tomorrow for MM back by 10 am"
     :destination "pool" :ret-time "10:00 am" :missing (:dep-time))
    ("for pool tomorrow for MM leaving at 8 am"
     :destination "pool" :dep-time "8:00 am" :missing (:ret-time))
    ("back by 10 am"
     :ret-time "10:00 am" :missing (:destination :day :passengers :dep-time))
    ("hello there"
     :missing (:destination :day :passengers :dep-time :ret-time))
    ;; a weekday written next to the date must not win over the date
    ("ZZ and QQ need the DGH for a test run on Saturday September 12, out at 3 pm and home by 5 pm"
     :day-md "September 12" :passengers ("ZZ" "QQ") :vehicle :dgh
     :dep-time "3:00 pm" :ret-time "5:00 pm" :missing nil)
    ("book a van to the test lab on Sat Sep 12 for ZZ at 9 am to 10 am"
     :destination "test lab" :day-md "September 12" :passengers ("ZZ")
     :dep-time "9:00 am" :ret-time "10:00 am" :missing nil)
    ("MM to the dentist on Saturday, September 12th leaving at 8:30 and back around 11"
     :destination "dentist" :day-md "September 12" :passengers ("MM")
     :dep-time "8:30 am" :ret-time "11:00 am" :missing nil)
    ;; "this coming Tuesday" is one day phrase: "coming" is not a destination
    ("MM to the dentist this coming Tuesday leaving at 8:30 and back around 11"
     :destination "dentist" :day-contains "tuesday" :passengers ("MM")
     :dep-time "8:30 am" :ret-time "11:00 am" :missing nil)
    ;; a day-first month-day
    ("MM to the pool on the 22nd of April, 9 am to noon"
     :destination "pool" :day-md "April 22" :passengers ("MM")
     :dep-time "9:00 am" :ret-time "12:00 pm" :missing nil)
    ;; "o'clock" between the hour and its meridiem, which the start of the
    ;; range shares: this message was once booked for 8 to 9 in the morning
    ("Book trip to the Detroit Airport pickup with BW as the driver and JC and BW as the returning passengers for yesterday from 8 to 9 o'clock p.m. Oct 11 Sunday. DGH is the vehicle."
     :destination "Detroit Airport" :day-md "October 11" :passengers ("BW" "JC")
     :vehicle :dgh :dep-time "8:00 pm" :ret-time "9:00 pm" :missing nil)
    ;; a day counted from today, in digits or in words, at either end
    ("BW to the pool in 3 days 9am to noon"
     :destination "pool" :day-like "in 3 days" :passengers ("BW")
     :dep-time "9:00 am" :ret-time "12:00 pm" :missing nil)
    ("in two days MM and GG to the dentist, leaving at 8 back by 11"
     :destination "dentist" :day-like "in 2 days" :passengers ("MM" "GG")
     :dep-time "8:00 am" :ret-time "11:00 am" :missing nil)
    ;; hours are not a day
    ("BW to the pool in 3 hours"
     :missing-includes (:day)))
  "Free-form sentences the regex parser could not handle.")

(defparameter *booking-corpus* (append *legacy-corpus* *free-form-corpus*))

(defexperiment booking-corpus
    (:suite booking-nlp
     :factors ((entry *booking-corpus*))
     :claim "each sentence of the corpus is read as it was read when it was added")
  ;; A point each, so that a sentence that fails, or signals, stops none
  ;; after it, and the report names it.
  (destructuring-bind (text &rest expected) entry
    (check-request text (bn:parse-booking text) expected)))

;;; --- Focused unit tests ---

(deftest gazetteer (:suite booking-nlp)
  (expect (string= "SHMS"
                   (bn:booking-request-destination
                    (bn:parse-booking "add GG to the SHMS trip on Thursday"
                                      :known-destinations '("SHMS" "Shrine")))))
  ;; the sheet's spelling is used, not the user's
  (expect (string= "Saint Marys Church"
                   (bn:booking-request-destination
                    (bn:parse-booking "going to saint marys church for MM tomorrow 9am to noon"
                                      :known-destinations '("Saint Marys Church")))))
  (expect (string= "Pool"
                   (bn:booking-request-destination
                    (bn:parse-booking "for GG going to the pool tomorrow" :known-destinations '("Pool")))))
  ;; a known destination that looks like initials is not taken as a passenger
  (let ((req (bn:parse-booking "BW to SJU tomorrow 9am to noon" :known-destinations '("SJU"))))
    (expect (string= "SJU" (bn:booking-request-destination req)))
    (expect (equal '("BW") (bn:booking-request-passengers req))))
  ;; ... but without the gazetteer it is (documented limitation)
  (let ((req (bn:parse-booking "BW to SJU tomorrow 9am to noon")))
    (expect (equal '("BW" "SJU") (bn:booking-request-passengers req)))
    (expect (member :destination (bn:booking-request-missing req))))
  ;; unknown destinations are unaffected by the gazetteer
  (expect (string= "dentist"
                   (bn:booking-request-destination
                    (bn:parse-booking "to the dentist for MM tomorrow 9am to noon"
                                      :known-destinations '("SHMS" "Pool"))))))

(deftest host-time-zone (:suite booking-nlp)
  ;; LOCAL-TIME reads its zone when it is loaded.  The executable, saved from
  ;; a Guix build container without /etc/localtime, kept UTC, so from 7 pm EST
  ;; the bot took Tuesday for today (2026-12-07): its reminders came a day early.
  (let ((local-time:*default-timezone* local-time:+utc-zone+)
        (log (make-string-output-stream))
        ;; Monday December 7 2026, 7:25 pm EST
        (evening (local-time:encode-timestamp 0 0 25 0 8 12 2026
                                              :timezone local-time:+utc-zone+)))
    (let ((*error-output* log))
      (bn:use-host-time-zone
       (asdf:system-relative-pathname :local-time "zoneinfo/America/Toronto")))
    (expect (= -18000 (local-time:timestamp-subtimezone evening local-time:*default-timezone*)))
    (let ((bn:*now* evening))
      (expect (= 7 (local-time:timestamp-day (bn:today)))))
    ;; no zone file: UTC, as the C library takes it, and a line in the log
    (let ((*error-output* log))
      (bn:use-host-time-zone #p"/nonexistent/localtime"))
    (expect (eq local-time:+utc-zone+ local-time:*default-timezone*))
    (expect (search "cannot read /nonexistent/localtime" (get-output-stream-string log)))
    (let ((bn:*now* evening))
      (expect (= 8 (local-time:timestamp-day (bn:today)))))))

(deftest day-phrase-reading (:suite booking-nlp)
  ;; Pinned to Wednesday April 22 2026.
  (let ((bn:*now* (local-time:encode-timestamp 0 0 0 12 22 4 2026)))
    (flet ((reads-as (expected phrase)
             (let ((day (bn:parse-day phrase)))
               (expect (equal expected
                              (and day (local-time:format-timestring
                                        nil day :format '((:year 4) #\- (:month 2) #\- (:day 2)))))
                       (format nil "~s reads as ~a" phrase expected)))))
      (reads-as "2026-04-22" "today")
      (reads-as "2026-04-22" "tonight")
      (reads-as "2026-04-23" "tomorrow morning")
      (reads-as "2026-04-24" "the day after tomorrow")
      (reads-as "2026-04-25" "in 3 days")
      (reads-as "2026-04-25" "in three days")
      (reads-as "2026-04-23" "in 1 day")
      (reads-as "2026-05-22" "in 30 days")
      ;; a weekday is the next one after today, abbreviated or possessive
      (reads-as "2026-04-28" "Tues")
      (reads-as "2026-04-23" "Thursday's")
      (reads-as "2026-04-25" "Sat")
      (reads-as "2026-04-29" "Wednesday")
      (reads-as "2026-04-28" "next Tuesday")
      (reads-as "2026-04-28" "this coming Tues")
      (reads-as "2026-04-28" "the coming Tuesday")
      (reads-as "2026-04-28" "upcoming Tuesday")
      (reads-as "2026-04-21" "last Tuesday")
      ;; ... or that day of a Monday-to-Sunday week
      (reads-as "2026-04-28" "Tuesday next week")
      (reads-as "2026-04-28" "next week Tuesday")
      (reads-as "2026-05-03" "Sunday next week")
      (reads-as "2026-04-21" "this week Tuesday")
      ;; month-days, either way round, are the nearest, even once past
      (reads-as "2026-04-11" "April 11th")
      (reads-as "2026-04-11" "Apr. 11")
      (reads-as "2026-04-11" "11th of April")
      (reads-as "2026-04-22" "the 22nd of April")
      (reads-as "2027-04-22" "April 22 2027")
      (reads-as "2026-04-22" "4/22")
      (reads-as "2026-04-22" "4/22/26")
      (reads-as "2026-04-22" "4/22/2026")
      (reads-as "2026-09-08" "2026-09-08")
      ;; ... so across a year's end, last year's or next year's
      (reads-as "2025-12-28" "December 28")
      (reads-as "2025-12-28" "12/28")
      (reads-as "2026-10-01" "October 1")
      ;; a weekday next to a month-day is not believed over the date
      (reads-as "2026-09-12" "Saturday September 12")
      (reads-as "2026-09-12" "Saturday, September 12")
      (reads-as "2026-09-12" "Sat Sep 12")
      (reads-as "2026-09-12" "next Saturday the 12th of September")
      ;; anything else is unread rather than guessed at
      (reads-as nil "Tuesday 7")
      (reads-as nil "in a day")
      (reads-as nil "in 3 weeks")
      (reads-as nil "February 30")
      (reads-as nil "gibberish nonsense")
      (reads-as nil "")))
  ;; a booking's month-day in December is of the January to come
  (let* ((bn:*now* (local-time:encode-timestamp 0 0 0 12 30 12 2026))
         (req (bn:parse-booking "for pool for MM on January 2 at 8 am to 9 am")))
    (expect-equal "Saturday January 2" (bn:booking-request-day req))
    (expect (= 2027 (local-time:timestamp-year (bn:booking-request-day-datetime req))))
    ;; YEAR settles it otherwise
    (expect (= 2025 (local-time:timestamp-year (bn:parse-day "January 2" :year 2025))))
    (expect (= 2028 (local-time:timestamp-year (bn:parse-day "January 2 2028" :year 2025)))))
  ;; ... and a day-first one resolves at all
  (let ((dt (bn:booking-request-day-datetime
             (bn:parse-booking "MM to the pool on the 22nd of April, 9 am to noon"))))
    (expect dt)
    (expect (= 4 (and dt (local-time:timestamp-month dt))))
    (expect (= 22 (and dt (local-time:timestamp-day dt))))))

(deftest clock-reading (:suite booking-nlp)
  (loop for (minutes text) in '((420 "7") (450 "7:30") (1020 "5") (720 "12")
                                (1170 "7.30pm") (1140 "7 p.m.") (1260 "nine o'clock pm")
                                (540 "nine o’clock") (0 "12 am") (720 "12:00 pm")
                                (1140 "19:00") (900 "15pm") (720 "noon") (0 "midnight")
                                ;; the 24-hour clock, with or without a colon:
                                ;; a leading zero is the morning, as written
                                (1050 "1730") (1050 "17:30") (1045 "1725") (690 "1130")
                                (720 "1200") (0 "0000") (510 "0830") (90 "0130")
                                (90 "01:30") (330 "05:30") (1410 "1130pm") (810 "0130 pm")
                                (nil "2400") (nil "1760") (nil "930") (nil "17305")
                                (nil "24") (nil "9:60") (nil "TBD") (nil "") (nil nil))
        do (expect (eql minutes (bn:parse-clock text))
                   (format nil "~s reads as ~a" text minutes)))
  ;; whether a time read as the morning could as well be the evening
  (loop for (evening-too text) in '((t "9:30") (t "1130") (t "6") (t "nine o'clock")
                                    (nil "5") (nil "12:30") (nil "0930") (nil "9:30 am")
                                    (nil "19:00") (nil "noon") (nil "TBD"))
        do (expect (eq evening-too (nth-value 1 (bn:parse-clock text)))
                   (format nil "~s could be the evening: ~a" text evening-too))))

(deftest month-number (:suite booking-nlp)
  ;; the months as the sheet's tab names abbreviate them, among others
  (loop for (month word) in '((1 "Jan") (3 "Mar") (4 "apr") (5 "May") (9 "Sept.")
                              (12 "Dec") (1 "January") (nil "Xyz") (nil "Ma")
                              (nil "Week") (nil ""))
        do (expect (eql month (bn:month-number word))
                   (format nil "~s reads as ~a" word month))))

(deftest coming-weekday-is-one-date-span (:suite booking-nlp)
  ;; "this coming Tuesday" is one date span, so "coming" is not left over
  ;; as a destination, and it resolves to a Tuesday
  (let ((req (bn:parse-booking "when is my ride home this coming tuesday")))
    (expect (not (bn:booking-request-destination req)))
    (expect (string= "this coming tuesday" (bn:booking-request-day-phrase req)))
    (expect (search "Tuesday" (bn:booking-request-day req)))))

(deftest lowercase-initials (:suite booking-nlp)
  (flet ((passengers (text &optional known)
           (bn:booking-request-passengers (bn:parse-booking text :known-initials known))))
    ;; without a list of who exists, initials need capitals
    (expect (not (passengers "bw and mm to the pool thurs 7-9pm")))
    ;; with one, the lowercase ones are read, upcased, in order
    (expect (equal '("BW" "MM") (passengers "bw and mm to the pool thurs 7-9pm" '("MM" "BW"))))
    (expect (equal '("DMM" "CG") (passengers "dmm and cg want the van to the pool thurs 7-9pm"
                                             '("CG" "DMM"))))
    ;; mixed with capitals, and in mixed case
    (expect (equal '("BW" "MM") (passengers "BW and mm to the pool tomorrow 7-9pm" '("MM"))))
    (expect (equal '("DMM") (passengers "Dmm to the pool tomorrow 7-9pm" '("DMM"))))
    ;; a lowercase word nobody goes by is not a passenger
    (expect (not (passengers "zz to the pool tomorrow 7-9pm" '("BW"))))
    ;; nor is a word the sentence needs, even if somebody's initials spell it
    (expect (equal '("BW") (passengers "bw to the pool on sat 7-9pm" '("BW" "TO" "SAT")))))
  ;; a short destination stays the destination
  (let ((req (bn:parse-booking "take bw to the gym tomorrow 7-9pm" :known-initials '("BW"))))
    (expect (equal '("BW") (bn:booking-request-passengers req)))
    (expect (string= "gym" (bn:booking-request-destination req)))
    (expect (not (bn:booking-request-missing req))))
  ;; the words that could be somebody's initials, so BOOK-NATURAL knows
  ;; whether reading the sheet's might help
  (expect (equal '("bw" "mm") (bn:possible-initials "bw and mm to the pool thurs 7-9pm")))
  (expect (equal '("gym") (bn:possible-initials "take the van to the gym on sat")))
  (expect (not (bn:possible-initials "for the pool for MM 8 am to 10 am")))
  (expect (not (bn:possible-initials "tomorrow at 8 am"))))

(deftest time-roles (:suite booking-nlp)
  (flet ((times (text)
           (let ((r (bn:parse-booking text)))
             (list (bn:booking-request-dep-time r) (bn:booking-request-ret-time r)))))
    (expect (equal '("8:00 am" "10:00 am") (times "at 8 am to 10 am")))
    (expect (equal '(nil "10:00 am") (times "back by 10 am")))
    (expect (equal '("8:00 am" nil) (times "leaving at 8 am")))
    (expect (equal '("8:00 am" nil) (times "at 8 am")))
    (expect (equal '("8:30 am" "11:00 am") (times "leaving at 8:30 and back around 11")))
    (expect (equal '("7:00 pm" "9:00 pm") (times "7-9pm")))
    (expect (equal '("7:00 pm" "9:00 pm") (times "7 to 9 pm")))
    (expect (equal '("8:30 am" "10:00 am") (times "from 8:30 to 10")))
    (expect (equal '("2:00 pm" "5:00 pm") (times "leaving at 2 back by 5")))
    (expect (equal '("9:00 am" "12:00 pm") (times "out at 9 and home by noon")))
    (expect (equal '("6:00 am" "12:00 am") (times "departing 6am, back by midnight")))
    (expect (equal '("12:00 pm" "2:00 pm") (times "12 pm to 2 pm")))
    (expect (equal '("9:30 am" "11:30 am") (times "9:30 a.m. until 11:30 a.m.")))
    ;; the return cue may come first
    (expect (equal '("8:00 am" "10:00 am") (times "back by 10 am, leaving at 8 am")))
    ;; a return after midnight-ish inference: return earlier than departure without meridiem
    (expect (equal '("10:00 am" "1:00 pm") (times "leaving at 10 am and back at 1")))
    ;; the start of a range shares the end's meridiem after a cue as well
    (expect (equal '("8:00 pm" "9:00 pm") (times "from 8 to 9 pm")))
    (expect (equal '("8:30 pm" "10:00 pm") (times "from 8:30 to 10 pm")))
    (expect (equal '("8:00 am" "9:00 pm") (times "from 8 am to 9 pm")))
    ;; ... unless that would have the trip end before it starts
    (expect (equal '("11:00 am" "1:00 pm") (times "from 11 to 1 pm")))
    (expect (equal '("11:00 am" "1:00 pm") (times "11-1pm")))
    (expect (equal '("9:00 am" "12:00 pm") (times "9 to 12 pm")))
    ;; "o'clock" may stand between the hour and its meridiem, or alone
    (expect (equal '("8:00 pm" "9:00 pm") (times "from 8 to 9 o'clock p.m.")))
    (expect (equal '("8:00 pm" "9:00 pm") (times "from 8 o'clock to 9 o'clock pm")))
    (expect (equal '("9:00 pm" nil) (times "at nine o'clock pm")))
    (expect (equal '("9:00 am" nil) (times "at 9 o'clock")))
    (expect (equal '("8:00 am" "10:00 am") (times "leaving at eight o'clock and back by ten o'clock")))
    (expect (equal '(nil nil) (times "no times at all")))))

(deftest destination-selection (:suite booking-nlp)
  (flet ((dest (text &rest keys)
           (bn:booking-request-destination (apply #'bn:parse-booking text keys))))
    (expect (string= "haircut" (dest "for a haircut for GG at 1 pm to 2 pm")))
    (expect (string= "SHMS" (dest "add GG to the SHMS trip on Thursday")))
    (expect (string= "SHMS" (dest "add BW to Thursday's SHMS trip")))
    (expect (string= "dentist" (dest "take the DGH to the dentist tomorrow for BW at 8 am to 9 am")))
    (expect (string= "Saint Marys church"
                     (dest "going to Saint Marys church for the ordination with MM tomorrow out at 9 and home by noon")))
    (expect (string= "swimming" (dest "swimming tomorrow for CG 7pm-9pm")))
    (expect (string= "House of Prayer" (dest "to the House of Prayer for MM tomorrow 9 am to 10 am")))
    (expect (string= "seminary ordination" (dest "for BW tomorrow 9 am to 10 am for seminary ordination")))
    ;; the vehicle noun is never the destination
    (expect (string= "pool" (dest "book the van for the pool tomorrow for MM 8 am to 10 am")))
    ;; nothing but request words
    (expect (not (dest "no structure here")))
    (expect (not (dest "book the van for MM")))
    (expect (not (dest "tomorrow at 8 am to 10 am for MM")))
    (expect (not (dest "hello there")))))

(deftest vehicles (:suite booking-nlp)
  (flet ((veh (text) (bn:booking-request-vehicle (bn:parse-booking text))))
    (expect (eq :dgh (veh "take the DGH to the pool")))
    (expect (eq :lgh (veh "in the LGH")))
    (expect (eq :chevy (veh "use Chevy")))
    (expect (eq :chevy (veh "the chevrolet")))
    (expect (eq :personal (veh "take the personal car")))
    (expect (eq :personal (veh "my personal vehicle")))
    (expect (eq :dgh (veh "DGH to the pool for MM")))
    (expect (not (veh "the van to the pool")))
    (expect (not (veh "a personal matter")))
    (expect (not (veh "for the pool for MM")))))

(deftest passengers (:suite booking-nlp)
  (flet ((pax (text) (bn:booking-request-passengers (bn:parse-booking text))))
    (expect (equal '("CG" "BW") (pax "for CG and BW")))
    (expect (equal '("MM" "DM" "CG") (pax "with MM DM and CG")))
    (expect (equal '("MM" "DM" "CG") (pax "MM, DM & CG")))
    (expect (equal '("CG") (pax "CG and CG")))
    (expect (equal '("CGB") (pax "for CGB")))
    (expect (equal '() (pax "for SHMS at 9 AM to 10 PM")))
    (expect (equal '() (pax "the DGH and LGH")))
    (expect (equal '() (pax "OK FYI")))
    (expect (equal '() (pax "cg and bw")))))

(deftest request-structure (:suite booking-nlp)
  (let ((req (bn:parse-booking "Can BW and MM take the DGH to the dentist tomorrow morning, leaving at 8:30 and back around 11?")))
    (expect (bn:booking-request-p req))
    (expect (nlp:doc-p (bn:booking-request-doc req)))
    (expect (string= "tomorrow morning" (bn:booking-request-day-phrase req)))
    (expect (bn:booking-request-day-datetime req))
    (expect (string= "8:30" (bn:booking-request-dep-phrase req)))
    (expect (string= "11" (bn:booking-request-ret-phrase req)))
    (expect (equal '() (bn:booking-request-missing req)))
    (expect (equal '(:destination :day :passengers :dep-time :ret-time :vehicle)
                   (loop for (k nil) on (bn:booking-request-understood req) by #'cddr collect k)))
    (expect (string= "dentist" (getf (bn:booking-request-understood req) :destination))))
  (let ((req (bn:parse-booking "hello there")))
    (expect (equal '() (bn:booking-request-understood req)))
    (expect (equal bn:*booking-slots* (bn:booking-request-missing req)))))

(deftest booking-incomplete-report (:suite booking-nlp)
  (let* ((c (make-condition 'bn:booking-incomplete
                            :missing '(:day :passengers)
                            :understood '(:destination "swimming" :dep-time "7:00 pm"
                                          :ret-time "9:00 pm" :vehicle :dgh)
                            :text "x"))
         (report (princ-to-string c)))
    (expect (typep c 'error))
    (expect (equal '(:day :passengers) (bn:booking-incomplete-missing c)))
    (expect (string= "x" (bn:booking-incomplete-text c)))
    (expect (not (bn:booking-incomplete-preamble c)))
    (expect (search "destination: swimming" report))
    (expect (search "departure time: 7:00 pm" report))
    (expect (search "return time: 9:00 pm" report))
    (expect (search "vehicle: DGH" report))
    (expect (search "the day and the passengers" report))
    (expect (search (bn:missing-piece-hint :day) report))
    (expect (search (bn:missing-piece-hint :passengers) report))
    (expect (not (search (bn:missing-piece-hint :destination) report)))
    ;; it says plainly that nothing was written, and that the retry is a
    ;; whole new /book, not just the missing words
    (expect (= 0 (search "Nothing is booked yet — I still need the day and the passengers." report)))
    (expect (search "Please re-send the whole `/book` request with the day and the passengers added."
                    report)))
  ;; preamble first, three missing pieces, nothing understood
  (let ((report (princ-to-string
                 (make-condition 'bn:booking-incomplete
                                 :missing '(:destination :dep-time :ret-time)
                                 :preamble "Context line."))))
    (expect (= 0 (search "Context line." report)))
    (expect (search "the destination, the departure time and the return time" report))
    (expect (not (search "What I understood" report))))
  ;; a single missing piece reads naturally
  (let ((report (princ-to-string
                 (make-condition 'bn:booking-incomplete :missing '(:ret-time)))))
    (expect (search "I still need the return time." report)))
  (dolist (slot bn:*booking-slots*)
    (expect (bn:missing-piece-hint slot) (format nil "hint for ~a" slot)))
  (expect (not (bn:missing-piece-hint :vehicle)))
  (expect (string= "departure time" (bn:slot-label :dep-time)))
  (expect (string= "vehicle" (bn:slot-label :vehicle)))
  (expect (string= "bogus" (bn:slot-label :bogus))))

(deftest formatting-helpers (:suite booking-nlp)
  (expect (string= "12:00 am" (bn:format-time-12h 0 0)))
  (expect (string= "12:00 pm" (bn:format-time-12h 12 0)))
  (expect (string= "7:00 pm"  (bn:format-time-12h 19 0)))
  (expect (string= "11:30 am" (bn:format-time-12h 11 30)))
  (expect (string= "1:05 pm"  (bn:format-time-12h 13 5)))
  (expect (string= "Monday April 20" (bn:format-booking-day (bn:parse-day "April 20 2026"))))
  (expect (string= "Thursday January 1" (bn:format-booking-day (bn:parse-day "January 1 2026"))))
  (expect (= 12 (length bn:*month-names*)))
  (expect (string= "September" (nth 8 bn:*month-names*))))

;;; --- First-person resolution -------------------------------------------
;;;
;;; SLACK-BOT rewrites a message's "me"/"my"/"I" to the sender's initials
;;; before either parser sees it, so that "book me a van" names somebody.
;;; These tests pin the rewrite itself; the identity lookup that supplies the
;;; initials is tested in SLACK-BOT-TESTS.

(deftest self-reference-detection (:suite booking-nlp)
  ;; Every word and contraction *SELF-WORDS* / *SELF-CONTRACTIONS* cover.
  (dolist (text '("book me a van" "my ride to SHMS" "can I get a van"
                  "just myself thursday" "I'd like a van" "I'm going to SHMS"
                  "I'll take the DGH" "I've got a dentist appointment"
                  "BOOK ME A VAN" "Me and CG to the pool"))
    (expect (bn:self-reference-p text) (format nil "~s refers to its sender" text)))
  ;; A word that merely contains one must not count, nor must other people's
  ;; initials -- "MM" and "DM" both live inside the sender word "DMM".
  (dolist (text '("meet CG at home before the SHMS trip"
                  "book a van for CG and MM to the pool"
                  "add DMM to the SHMS trip"
                  "the Chevy is in the shop"
                  "" "   ")
           )
    (expect (not (bn:self-reference-p text)) (format nil "~s refers to nobody" text)))
  (expect (not (bn:self-reference-p nil))))

(deftest resolve-self-reference-rewrites (:suite booking-nlp)
  (macrolet ((rewrites (input expected)
               `(expect (string= ,expected (bn:resolve-self-reference ,input "DMM")))))
    ;; Bare words.
    (rewrites "book me a van to the dentist tomorrow 9 to 11"
              "book DMM a van to the dentist tomorrow 9 to 11")
    (rewrites "my ride to SHMS thursday" "DMM ride to SHMS thursday")
    (rewrites "just myself, thursday 9 to 11 to SHMS"
              "just DMM, thursday 9 to 11 to SHMS")
    (rewrites "can I get a van to the pool sat 8 to 10 am"
              "can DMM get a van to the pool sat 8 to 10 am")
    ;; Contractions expand to a clause rather than "DMM'd", whose tokens no
    ;; longer look like initials.
    (rewrites "I'd like a van for the pool sat 8-10"
              "DMM would like a van for the pool sat 8-10")
    (rewrites "I'm going to SHMS thursday" "DMM is going to SHMS thursday")
    (rewrites "I'll take the DGH tomorrow" "DMM will take the DGH tomorrow")
    (rewrites "I've got a dentist appointment" "DMM has got a dentist appointment")
    ;; The typographic apostrophe Slack's phone clients substitute.
    (rewrites "I’d like a van" "DMM would like a van")
    ;; Case is ignored on the way in; the initials are written as given.
    (rewrites "BOOK ME A VAN" "BOOK DMM A VAN")
    ;; Alongside other passengers, in either order.
    (rewrites "me and CG to the pool" "DMM and CG to the pool")
    (rewrites "CG and I need a van" "CG and DMM need a van")
    ;; Left alone: words that merely contain a self-word, and initials that
    ;; are substrings of the sender's own.
    (rewrites "meet CG at home before the SHMS trip"
              "meet CG at home before the SHMS trip")
    (rewrites "book a van for CG and MM to the pool"
              "book a van for CG and MM to the pool"))
  ;; Non-strings pass through rather than signalling.
  (expect (eq nil (bn:resolve-self-reference nil "DMM")))
  (expect (string= "book me a van" (bn:resolve-self-reference "book me a van" nil))))

;; The whole point of rewriting before parsing: PARSE-BOOKING must read the
;; result as a complete booking for the sender.  Three-letter initials are used
;; throughout because DMM and FBM are the cases this was built for.
(deftest resolved-self-reference-parses (:suite booking-nlp)
  (dolist (case '(("book me a van to the dentist tomorrow 9 to 11" "DMM" ("DMM") "dentist")
                  ("I'd like a van for the pool tomorrow 8 to 10 am" "DMM" ("DMM") "pool")
                  ("can I get a van to the pool tomorrow 8 to 10 am" "FBM" ("FBM") "pool")
                  ("me and CG to the pool tomorrow 8 to 10 am" "FBM" ("FBM" "CG") "pool")
                  ("CG and I need a van to the pool tomorrow 8 to 10 am"
                   "DMM" ("CG" "DMM") "pool")))
    (destructuring-bind (text initial expected-pax expected-dest) case
      (let ((req (bn:parse-booking (bn:resolve-self-reference text initial))))
        (expect (equal expected-pax (bn:booking-request-passengers req)) (format nil "~s resolves to ~a" text expected-pax))
        (expect (string= expected-dest (bn:booking-request-destination req)))
        (expect (not (bn:booking-request-missing req)) (format nil "~s is complete once resolved" text))))))

;; An unresolved ME or MY -- the sender could not be identified -- must not
;; become a passenger of that name, or the sheet gains a person who does not
;; exist.
(deftest me-is-never-a-passenger (:suite booking-nlp)
  (let ((req (bn:parse-booking "BOOK ME A VAN TO THE POOL TOMORROW 8 TO 10 AM")))
    (expect (not (bn:booking-request-passengers req)))
    (expect (member :passengers (bn:booking-request-missing req))))
  (let ((req (bn:parse-booking "MY RIDE TO SHMS TOMORROW 8 TO 10 AM")))
    (expect (not (bn:booking-request-passengers req)))))

(deftest revise-booking (:suite booking-nlp)
  ;; The answer `edit ...` to a booking's confirmation: each piece it names
  ;; replaces the request's, and the rest stand.
  (let ((base (bn:parse-booking "BW and MM to the pool on April 9 7-9pm")))
    (flet ((revise (text)
             (bn:revise-booking base text :known-initials '("GG")
                                          :known-destinations '("SHMS")))
           (fields (req)
             (list (bn:booking-request-destination req)
                   (bn:booking-request-passengers req)
                   (bn:booking-request-dep-time req)
                   (bn:booking-request-ret-time req)
                   (bn:booking-request-vehicle req))))
      (multiple-value-bind (req changed) (revise "8 to 10pm")
        (expect (equal '(:dep-time :ret-time) changed))
        (expect (equal '("pool" ("BW" "MM") "8:00 pm" "10:00 pm" nil) (fields req))))
      ;; a lone time is read against the one it pairs with
      (expect (equal '("7:00 pm" "10:00 pm") (subseq (fields (revise "back at 10")) 2 4)))
      (expect (equal '("8:00 pm" "9:00 pm") (subseq (fields (revise "leaving at 8")) 2 4)))
      ;; ...but an am or pm the edit says is kept
      (expect (equal '("7:00 pm" "10:00 am") (subseq (fields (revise "back at 10 am")) 2 4)))
      (expect (eq :lgh (bn:booking-request-vehicle (revise "take the LGH"))))
      (expect (string= (month-day-string "April 10")
                       (string-downcase (bn:booking-request-day (revise "April 10")))))
      (multiple-value-bind (req changed) (revise "in 4 days")
        (expect (equal '(:day) changed))
        (expect (string= (day-string "in 4 days") (string-downcase (bn:booking-request-day req)))))
      ;; passengers named replace the list; "add" puts them on it
      (expect (equal '("GG") (bn:booking-request-passengers (revise "for gg"))))
      (expect (equal '("BW" "MM" "GG") (bn:booking-request-passengers (revise "add GG"))))
      (expect (equal '("BW" "MM" "GG") (bn:booking-request-passengers (revise "add GG and BW"))))
      ;; a destination needs a cue: leftover words are not one
      (expect (string= "dentist" (bn:booking-request-destination (revise "to the dentist"))))
      (expect (string= "SHMS" (bn:booking-request-destination (revise "the SHMS trip"))))
      (multiple-value-bind (req changed) (revise "back by 11 instead")
        (expect (equal '(:ret-time) changed))
        (expect (string= "pool" (bn:booking-request-destination req))))
      ;; an edit that names nothing changes nothing
      (dolist (text '("" "please" "change it"))
        (multiple-value-bind (req changed) (revise text)
          (expect (not changed) text)
          (expect (eq base req) text)))
      ;; the request it was given is left alone
      (expect (equal '("pool" ("BW" "MM") "7:00 pm" "9:00 pm" nil) (fields base)))
      (expect (null (bn:booking-request-missing (revise "take the LGH")))))))

;;; --- Properties ---

(defun year-month-day (timestamp)
  (and timestamp
       (list (local-time:timestamp-year timestamp)
             (local-time:timestamp-month timestamp)
             (local-time:timestamp-day timestamp))))

(deftest days-read-back-as-written
    (:suite booking-nlp :trials 3000 :evidence (:max-failure-rate 1/1000)
     :claim "a day within half a year, written as the bot writes it, with its year or without, is read back as that day")
  (with-factors ((now (integers 3976214400 4133980800)) ; a moment of 2026 to 2030
                 (days-off (integers -182 182))
                 (with-year (booleans)))
    (let* ((bn:*now* (local-time:universal-to-timestamp now))
           (day (local-time:timestamp+ (bn:today) days-off :day))
           (text (if with-year
                     (format nil "~A ~D" (bn:format-booking-day day) (local-time:timestamp-year day))
                     (bn:format-booking-day day))))
      (expect-equal (year-month-day day) (year-month-day (bn:parse-day text))
                    :description text))))
