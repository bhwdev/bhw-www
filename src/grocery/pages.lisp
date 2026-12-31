;;;; SPDX-FileCopyrightText: 2026  Ben H. W.<foss@bhw.name>
;;;; SPDX-License-Identifier: AGPL-3.0-or-later

(uiop:define-package #:bhw/grocery/pages
  (:use #:common-lisp)
  (:import-from #:clog
                #:add-close-hook #:attach-as-child #:attribute #:client-timezone-offset
                #:clog-form-element #:create-child #:create-div #:document-element #:focus #:head-element
                #:html-document #:inner-html #:local-state #:location #:post #:print-window
                #:request-path #:set-on-local #:set-on-new-window #:set-on-page-events
                #:title #:url #:value #:window)
  (:import-from #:cl-ppcre)
  (:import-from #:clog-local #:cat #:fields #:put)
  (:import-from #:bhw/site/layout #:escape-html)
  (:import-from #:bhw/plp/session #:clock-text)
  (:import-from #:bhw/grocery/run #:amount-text #:amount-of)
  (:local-nicknames (#:catalogue #:bhw/grocery/catalogue)
                    (#:layout #:bhw/site/layout)
                    (#:live #:bhw/grocery/live)
                    (#:local #:bhw/grocery/local)
                    (#:run #:bhw/grocery/run))
  (:export #:register-routes
           #:front-parts #:member-parts #:check-parts #:items-parts
           #:list-html #:blank-html #:matching-items #:day-text)
  (:documentation
   "The household's grocery pages, for a phone.

  /grocery             the list so far, and who has not put their initials to it
  /grocery/for/BW      what BW asks for
  /grocery/check       the final check against the kitchen: how much to buy
  /grocery/shop/BW     the shopping, as BW does it (BHW/GROCERY/LOCAL)
  /grocery/items       what is known of each item, and the ways through the shops
  /grocery/print       the list on paper; /grocery/print/blank the empty form
  /grocery/past/N      a closed list

A page is a shell of HTML and a function that says what each part of it holds
\(OPEN-PAGE); after every change, whoever made it, the parts that changed are
drawn again.  What is tapped or typed comes back as an event by the element's
data-do or data-name attribute (CLOG:SET-ON-PAGE-EVENTS).  Nothing that is typed
in stands in a part that others' changes draw again.

Anyone may open and change everything: the household wants no passwords.  What
they send is bounded, and closed lists cannot be changed."))

(in-package #:bhw/grocery/pages)

;;; The frame of a page

(defun setup-page (body page-title)
  "Give BODY's document the stylesheets, the reader's colour theme and
PAGE-TITLE, and keep search engines from indexing it."
  (let* ((document (html-document body)) (head (head-element document)))
    (layout:link-global-stylesheet document)
    (layout:apply-theme body)
    (dolist (html '("<link rel='stylesheet' href='/assets/grocery.css' type='text/css'>"
                    "<meta name='robots' content='noindex, nofollow'>"
                    "<meta name='viewport' content='width=device-width, initial-scale=1'>"))
      (create-child head html))
    (setf (title document) page-title)))

(defun open-page (body page-title shell parts &key on-event before-draw)
  "Show SHELL, HTML, as BODY's page, with PARTS, a function of no arguments that
gives a list of (id kind text), what the element ID holds: KIND is :HTML, :VALUE,
or an attribute.  A field with a :VALUE has for its id three characters and its
data-name, so that what is typed in it is known to be there and is not sent back,
over what has been typed since; one that stands in an :HTML part comes after it
in the list, with that part's id and a hyphen before its own.  They are drawn at once, after each change to the lists and
after each event, which ON-EVENT is called with; BEFORE-DRAW is called before.
Returns a function that gives the element of an id."
  (setup-page body page-title)
  (let ((root (create-div body :content shell))
        (elements (make-hash-table :test #'equal))
        (drawn (make-hash-table :test #'equal)))
    (labels ((element (id)
               (or (gethash id elements)
                   (setf (gethash id elements)
                         (attach-as-child root id :clog-type 'clog-form-element))))
             (forget-within (id)
               ;; The fields of a part drawn again are other elements, and empty.
               (let ((prefix (cat id "-")))
                 (loop for key in (loop for key being the hash-keys of drawn collect key)
                       when (and (eq (cdr key) :value) (uiop:string-prefix-p prefix (car key)))
                         do (remhash key drawn)
                            (remhash (car key) elements))))
             (typed (event)
               (when (eq (first event) :input)
                 (loop for key being the hash-keys of drawn
                       when (and (eq (cdr key) :value) (string= (second event) (car key) :start2 3))
                         do (setf (gethash key drawn) (third event)))))
             (draw ()
               (when before-draw (funcall before-draw))
               (loop for (id kind text) in (funcall parts)
                     for key = (cons id kind)
                     unless (equal text (gethash key drawn))
                       do (setf (gethash key drawn) text)
                          (case kind
                            (:html (setf (inner-html (element id)) text)
                             (forget-within id))
                            (:value (setf (value (element id)) text))
                            (t (setf (attribute (element id) (string-downcase kind)) text))))))
      (draw)
      (when on-event
        (set-on-page-events root (lambda (event)
                                   (typed event)
                                   (funcall on-event event)
                                   (draw))))
      ;; A change is drawn in this page's thread, whichever made it.
      (let ((subscription (live:subscribe (lambda () (post body #'draw)))))
        (add-close-hook body (lambda () (live:unsubscribe subscription))))
      #'element)))

(defun bounded (text &optional (limit 80))
  (if (> (length text) limit) (subseq text 0 limit) text))

(defun head-html (&optional (here "") more)
  "The bar over each page."
  (format nil "<header class='gr-head'><a href='/grocery'>Groceries</a><span>~A</span>~@[~A~]</header>"
          here more))

(defun day-text (time offset)
  "The day of the universal time TIME where clocks are OFFSET minutes behind UTC,
as \"Sun 27 Dec 2026\"."
  (multiple-value-bind (second minute hour day month year weekday)
      (decode-universal-time (- time (* 60 offset)) 0)
    (declare (ignore second minute hour))
    (format nil "~A ~D ~A ~D"
            (nth weekday '("Mon" "Tue" "Wed" "Thu" "Fri" "Sat" "Sun")) day
            (nth (1- month) '("Jan" "Feb" "Mar" "Apr" "May" "Jun" "Jul" "Aug" "Sep"
                              "Oct" "Nov" "Dec"))
            year)))

(defun who-text (who)
  (format nil "~{~A~^, ~}" (loop for (initials amount) in who
                                 collect (cat initials " " (amount-text amount)))))

(defun join-html (strings) (format nil "~{~A~}" strings))

(defun options-html (options chosen)
  "The options of a select: (value text) each."
  (join-html (loop for (value text) in options
                   collect (format nil "<option value='~A'~:[~; selected~]>~A</option>"
                                   (escape-html value) (equal value chosen)
                                   (escape-html text)))))

(defun section-options (chosen)
  (options-html (mapcar (lambda (section) (list (first section) (second section)))
                        catalogue:*sections*)
                chosen))

(defun by-section (things section-of)
  "THINGS as (section-id . things), in the sheet's order, without empty ones."
  (loop for (id) in catalogue:*sections*
        for here = (remove id things :key section-of :test-not #'equal)
        when here collect (cons id here)))

;;; The day of the next trip, on two pages

(defun trip-html (prefix)
  "The line with the day, which opens the browser's date picker."
  (format nil "<p>Next grocery trip: <label class='gr-date'><b id='~A-trip-day'></b><input type='date' id='~:*~A-trip' data-name='trip' aria-label='Day of the next grocery trip'></label></p>"
          prefix))

(defun trip-parts (prefix page)
  (let ((date (getf (live:current-run) :trip)))
    (list (list (cat prefix "-trip-day") :html
                (if date (day-text (run:date-time date) 0) "choose a day"))
          (list (cat prefix "-trip") :value (or (getf page :trip) date "")))))

(defun trip-event (event page)
  "PAGE after EVENT, which may set the day.  What is no day yet, as while a year
is typed, is kept in PAGE's :TRIP."
  (destructuring-bind (kind what &optional text &rest more) event
    (declare (ignore more))
    (cond ((not (and (eq kind :input) (equal what "trip"))) (put page :trip nil))
          ((or (string= text "") (run:date-time text))
           (live:change-run #'run:set-trip (and (string/= text "") text))
           (put page :trip nil))
          (t (put page :trip (bounded text))))))

;;; How far the list is, on three pages

(defparameter *stages*
  '((:asking "Gathering") (:checking "Final check") (:final "Finalized")
    (:shopping "Shopping"))
  "What BHW/GROCERY/RUN:STAGE gives, in order, and what the pages call it.")

(defun stage-text (run)
  "What is going on with RUN, in a sentence."
  (let ((trip (format nil "trip ~D~@[ on ~A~]" (getf run :number)
                      (and (getf run :trip) (day-text (run:date-time (getf run :trip)) 0))))
        (rows (getf run :rows)))
    (ecase (run:stage run)
      (:asking (format nil "Gathering individual lists for ~A." trip))
      (:checking (format nil "Every individual list for ~A is in. The final check is next." trip))
      (:final (format nil "The grocery coordinator has finalized the combined list for ~A." trip))
      (:shopping (format nil "Grocery shopping for ~A is ongoing~@[, by ~{~A~^ and ~}~]: ~D of ~D got."
                         trip (getf run :shoppers)
                         (count-if (lambda (row) (getf row :got)) rows) (length rows))))))

(defun stage-html (run)
  "The stages of a list, those behind RUN ticked and the one it is at marked."
  (let ((at (position (run:stage run) *stages* :key #'first)))
    (format nil "<ol class='gr-stages'>~A</ol><p>~A</p>"
            (join-html
             (loop for (nil name) in *stages* for n from 0
                   collect (cond ((< n at) (format nil "<li class='gr-past'>✓ ~A</li>" name))
                                 ((= n at) (format nil "<li class='gr-now' aria-current='step'>~A</li>" name))
                                 (t (format nil "<li>~A</li>" name)))))
            (escape-html (stage-text run)))))

(defun stage-parts (prefix)
  (list (list (cat prefix "-stage") :html (stage-html (live:current-run)))))

;;; The front page

(defun front-parts (page)
  (let* ((run (live:current-run)) (open-p (eq (getf run :phase) :open)))
    (list*
     (list "gf-phase" :html
           (if open-p
               "Ask for what you want. It counts once you have put your initials to it."
               "<a href='/grocery/shop'>Go to the shopping</a>"))
     (list "gf-say" :html (escape-html (or (getf page :say) "")))
     (list "gf-people" :html
           (join-html (loop for (who signed) in (run:people run)
                            collect (format nil "<a class='gr-chip~:[~; gr-signed~]' href='/grocery/for/~A'>~A~:[~; ✓~]</a> "
                                            signed who who signed))))
     (list "gf-waiting" :html
           (let ((waiting (run:waiting run)))
             (if (and open-p waiting)
                 (format nil "No initials yet from ~{~A~^, ~}: what they had last time is on their page and does not count."
                         waiting)
                 "")))
     (list "gf-list" :html
           (let ((lines (if open-p (live:plan) (getf run :lines))))
             (if lines
                 (join-html
                  (loop for (section . here) in (by-section lines (lambda (line) (getf line :section)))
                        collect (format nil "<h3>~A</h3>" (escape-html (catalogue:section-name section)))
                        append (loop for line in here
                                     collect (format nil "<div class='gr-item'><span class='gr-what'><b>~A</b><small>~A</small></span><span class='gr-much'>~A</span></div>"
                                                     (escape-html (getf line :name))
                                                     (escape-html (who-text (getf line :who)))
                                                     (escape-html (amount-of (getf line :asked)
                                                                             (getf line :unit)))))))
                 "<p class='gr-quiet'>Nothing is asked for yet.</p>")))
     (append (stage-parts "gf") (trip-parts "gf" page)))))

(defparameter *front-shell*
  (format nil "<div class='gr-page'>~A<h1>Grocery list</h1><div id='gf-stage' role='status'></div>~A<p id='gf-phase'></p>
<h2>Who are you?</h2><div id='gf-people' class='gr-chips'></div>
<div class='gr-line'><input type='text' id='gf-who' data-name='who' maxlength='5' size='6' placeholder='Initials' autocapitalize='characters' autocomplete='off'>
<button class='gr-main' data-do='go'>That is me</button></div><p id='gf-say' class='gr-notice'></p>
<p id='gf-waiting' class='gr-quiet'></p>
<nav class='gr-links'><a href='/grocery/check'>Final check</a><a href='/grocery/shop'>Shopping</a>
<a href='/grocery/print'>Print</a><a href='/grocery/items'>Items &amp; aisles</a><a href='/grocery/past'>Past lists</a></nav>
<h2>Asked for so far</h2><div id='gf-list'></div></div>" (head-html) (trip-html "gf")))

(defun on-front (body)
  (let ((page (list :who "" :say nil :trip nil)))
    (flet ((go-on ()
             (let ((who (run:read-initials (getf page :who))))
               (if who
                   (setf (url (location body)) (format nil "/grocery/for/~A" who))
                   (setf page (put page :say "Initials are two to five letters."))))))
      (open-page body "Grocery list" *front-shell* (lambda () (front-parts page))
                 :on-event (lambda (event)
                             (setf page (trip-event event (put page :say nil)))
                             (cond ((equal (subseq event 0 2) '(:input "who"))
                                    (setf page (put page :who (bounded (third event)))))
                                   ((equal (subseq event 0 2) '(:click "go")) (go-on))
                                   ((equal (subseq event 0 2) '(:key "Enter")) (go-on))))))))

;;; What a member asks for

(defun matching-items (query kind)
  "The items on offer that have every word of QUERY in their name; of the kind
KIND, an item, if given."
  (let ((words (remove "" (fields (string-downcase query) " ") :test #'string=))
        (kind-name (and kind (string-downcase (format nil "~A, " (getf kind :name))))))
    (remove-if-not (lambda (item)
                     (let ((name (string-downcase (getf item :name))))
                       (and (not (getf item :hidden))
                            (or (null kind)
                                (and (not (getf item :kind-p))
                                     (uiop:string-prefix-p kind-name name)))
                            (every (lambda (word) (search word name)) words))))
                   (live:items))))

(defun chip-html (item asks)
  "ITEM as a button that asks for it, or that says it is asked for already."
  (let ((amount (second (assoc (getf item :id) asks :test #'equal))))
    (format nil "<button class='gr-chip~:[~; gr-on~]' data-do='~:[add~;kind~]' data-arg='~A'>~A~:[~;…~]~@[<small>, ~A</small>~]~@[ · ~A~]</button> "
            amount (getf item :kind-p) (getf item :id) (escape-html (getf item :name))
            (getf item :kind-p) (and (not (getf item :kind-p)) (size-text item))
            (and amount (amount-text amount)))))

(defun size-text (item)
  "What one of ITEM is, as HTML, or NIL when nobody has said and none is guessed."
  (let ((size (catalogue:size-of item)))
    (and (string/= size "") (escape-html size))))

(defun size-html (item open-p)
  "What one of ITEM is, under its name; while OPEN-P a button to say another."
  (let ((size (size-text item)))
    (cond (open-p
           (format nil "<button class='gr-plain gr-small' data-do='size' data-arg='~A'>~:[What is one of it?~;~:*1 = ~A~]</button>"
                   (getf item :id) size))
          (size (format nil "<small>1 = ~A</small>" size))
          (t ""))))

(defun tidy-unit (text) (bounded (clog-local:trim text) 24))

(defun ask-html (id item amount open-p)
  "The row of ITEM, which a member asks for.  Its amount, while it can change, is
a field, which holds what MEMBER-PARTS says apart: a change to it does not draw
the rows again under the finger."
  (format nil "<div class='gr-item'><span class='gr-what'><b>~A</b>~A</span>~A</div>"
          (escape-html (getf item :name))
          (size-html item open-p)
          (if open-p
              (format nil "<span class='gr-stepper'><button data-do='less' data-arg='~A' aria-label='Less'>−</button><input type='text' id='gm-asks-~:*~A' data-name='asks-~:*~A' inputmode='decimal' size='4' maxlength='8' autocomplete='off' aria-label='How much'><button data-do='more' data-arg='~:*~A' aria-label='More'>+</button><button data-do='drop' data-arg='~:*~A' aria-label='Remove'>✕</button></span>"
                      id)
              (format nil "<span class='gr-much'>~A</span>" (amount-text amount)))))

(defun typing-notice (text)
  "What to say of TEXT, typed as an amount: nothing while it may become one."
  (if (or (run:parse-amount text) (cl-ppcre:scan "\\A[0-9 .,/¼½¾]{0,6}\\z" text))
      ""
      "An amount is a number such as 2, 1.5 or 1/2."))

(defun member-parts (who page)
  (let* ((run (live:current-run)) (open-p (eq (getf run :phase) :open))
         (signed (run:signed-p run who)) (asks (run:asks-of run who))
         (query (string-trim " " (getf page :query)))
         (kind (and (getf page :kind) (live:find-item (getf page :kind))))
         (typing (getf page :typing))
         (sizing (and open-p (getf page :sizing) (live:find-item (getf page :sizing))))
         (searching (or kind (string/= query ""))))
    (append
     (list
      (list "gm-state" :html
            (cond ((not open-p) "The list is final, so this cannot change now: tell the shoppers. The next list opens when they are done, with what you have here.")
                  (signed "Your initials are on it: this counts. You can still change it.")
                  (asks "None of this counts until you put your initials to it. What you had last time is here already: change what is different.")
                  (t "Add what you want, then put your initials to it.")))
      (list "gm-say" :html (escape-html (or (getf page :say)
                                            (and typing (typing-notice (second typing)))
                                            "")))
      (list "gm-asks" :html
            (join-html
             (loop for (id amount) in asks
                   for item = (live:find-item id)
                   when item
                     collect (ask-html id item amount open-p))))
      (list "gm-add" :class (if open-p "" "gr-none"))
      (list "gm-search" :placeholder
            (if kind
                (format nil "Which ~A?" (string-downcase (getf kind :name)))
                "Search, or something new"))
      (list "gm-found" :html
            (if searching
                (let ((found (matching-items query kind)))
                  (format nil "~A~A"
                          (join-html (loop for item in found repeat 40
                                           collect (chip-html item asks)))
                          (cond (kind "<button data-do='back'>Not that</button>")
                                ((find-if (lambda (item)
                                            (and (not (getf item :kind-p))
                                                 (string= (catalogue:name-key query)
                                                          (catalogue:name-key (getf item :name)))))
                                          found)
                                 "")
                                (t "<p class='gr-quiet'>Or add it as something new, under:</p>"))))
                ""))
      (list "gm-new" :class (if searching "gr-line" "gr-line gr-none"))
      (list "gm-section" :class (if kind "gr-none" ""))
      (list "gm-own" :value (getf page :own))
      (list "gm-own-say" :html (escape-html (or (getf page :own-say) "")))
      (list "gm-sections" :class (if searching "gr-none" ""))
      (list "gm-sheet" :class (if sizing "gr-sheet gr-up" "gr-sheet"))
      (list "gm-sheet-title" :html (escape-html (or (getf sizing :name) "")))
      (list "gm-size" :value (or (getf page :size) ""))
      (list "gm-sign" :html
            (cond ((not open-p) "")
                  (signed (format nil "<button data-do='unsign'>✓ ~A. Take my initials off</button>" who))
                  (t (format nil "<button class='gr-main' data-do='sign'>Initial: ~A</button>" who))))
      (list "gm-leave" :html
            (cond ((not (and open-p (run:person-p run who))) "")
                  ((getf page :leaving)
                   (format nil "Take ~A and all of this off the list for good? <button data-do='leave'>Remove ~:*~A</button> <button data-do='stay'>No</button>" who))
                  (t (format nil "<button class='gr-plain' data-do='leaving'>~A has moved out</button>"
                             who)))))
     (stage-parts "gm")
     (trip-parts "gm" page)
     (when open-p
       (loop for (id amount) in asks
             when (live:find-item id)
               collect (list (cat "gm-asks-" id) :value
                             (if (equal id (first typing)) (second typing) (amount-text amount)))))
     (loop for (section) in catalogue:*sections*
           collect (list (format nil "gm-~A" section) :html
                         (join-html
                          (loop for item in (live:items)
                                when (and (equal (getf item :section) section)
                                          (not (getf item :hidden)))
                                  collect (chip-html item asks))))))))

(defun own-html ()
  "Under \"Other\": what is on no list yet, written in, and the section it is of."
  (format nil "<div class='gr-line'><input type='text' id='gm-own' data-name='own' maxlength='60' autocomplete='off' placeholder='Something not listed' aria-label='Something not listed'>
<label>It belongs under <select id='gm-own-section' data-name='own-section'>~A</select></label><button data-do='own'>Add</button></div><p id='gm-own-say' class='gr-notice'></p>"
          (section-options "other")))

(defun member-shell (who)
  (format nil "<div class='gr-page'>~A<h1>~A wants</h1><div id='gm-stage' role='status'></div>~A<p id='gm-state'></p>
<div id='gm-asks'></div><p id='gm-say' class='gr-notice'></p>
<div id='gm-add'><h2>Add</h2>
<div class='gr-line'><input type='text' id='gm-search' data-name='query' maxlength='60' autocomplete='off'></div>
<div id='gm-found' class='gr-chips'></div>
<div id='gm-new'><select id='gm-section' data-name='section'>~A</select><button data-do='new'>Add as new</button></div>
<div id='gm-sections'>~{~{<details><summary>~A</summary>~A<div id='gm-~A' class='gr-chips'></div></details>~}~}</div></div>
<div id='gm-leave' class='gr-quiet'></div><div id='gm-sign' class='gr-sign'></div>
<div id='gm-sheet' class='gr-sheet'><div class='gr-sheet-head'><h2 id='gm-sheet-title'></h2><button data-do='close' aria-label='Close'>✕</button></div>
<div class='gr-line'><label>One of it is a <input type='text' id='gm-size' data-name='size' maxlength='24' autocomplete='off' placeholder='32 oz jar, bag of 5'></label><button class='gr-main' data-do='save-size'>Save</button></div>
<p class='gr-quiet'>This is the same for everyone. What was asked for already keeps its number.</p></div></div>"
          (head-html who) who (trip-html "gm") (section-options "other")
          (loop for (id name) in catalogue:*sections*
                collect (list (escape-html name) (if (equal id "other") (own-html) "") id))))

(defun path-part (body place)
  "The PLACEth part of BODY's path: \"BW\" is the third of /grocery/for/BW."
  (nth place (fields (request-path body) "/")))

(defun no-such-page (body text)
  (open-page body "Grocery list"
             (format nil "<div class='gr-page'>~A<p>~A</p></div>" (head-html) text)
             (constantly '())))

(defun on-member (body)
  (let ((who (run:read-initials (path-part body 3))))
    (if (null who)
        (no-such-page body "Whose list? <a href='/grocery'>Start here</a>.")
        (let ((page (list :query "" :section "other" :kind nil :say nil :leaving nil
                          :own "" :own-section "other" :own-say nil :typing nil :trip nil
                          :sizing nil :size ""))
              (element nil))
          (labels ((change (function &rest arguments)
                     (apply #'live:change-run function who arguments))
                   (clear ()
                     (setf page (put (put page :query "") :kind nil)
                           (value (funcall element "gm-search")) ""))
                   (amount (id)
                     (second (assoc id (run:asks-of (live:current-run) who) :test #'equal)))
                   (ask-size (item)
                     (setf page (put (put page :sizing (getf item :id))
                                     :size (catalogue:size-of item)))
                     ;; once the sheet is drawn, as nothing hidden takes the focus
                     (post body (lambda () (focus (funcall element "gm-size")))))
                   (save-size ()
                     (when (getf page :sizing)
                       (live:change-item (getf page :sizing) :unit (tidy-unit (getf page :size))))
                     (setf page (put page :sizing nil)))
                   (add (item)
                     (when item
                       (unless (amount (getf item :id))
                         (change #'run:ask (getf item :id) 4)
                         ;; Who asks for what nobody has bought yet knows what it is.
                         (unless (size-text item) (ask-size item)))
                       (setf page (put page :say (format nil "~A is on your list."
                                                         (getf item :name))))
                       (when (or (getf page :kind) (string/= (getf page :query) ""))
                         (clear))))
                   (add-new ()
                     (let ((name (getf page :query)))
                       (unless (string= (catalogue:name-key name) "")
                         (add (live:new-item name (getf page :section)
                                             (and (getf page :kind)
                                                  (live:find-item (getf page :kind))))))))
                   (add-own ()
                     (let ((item (live:new-item (getf page :own) (getf page :own-section))))
                       (when item
                         (add item)
                         (setf page (put (put page :own "") :own-say
                                         (format nil "~A is on your list, under ~A."
                                                 (getf item :name)
                                                 (catalogue:section-name (getf item :section))))))))
                   (type-amount (id text)
                     ;; It counts as it is typed; the field keeps what was typed
                     ;; until something else is done.
                     (when (amount id)
                       (setf page (put page :typing (list id text)))
                       (let ((amount (run:parse-amount text)))
                         (when (and amount (plusp amount))
                           (change #'run:ask id amount))))))
            (setf element
                  (open-page
                   body (format nil "Groceries for ~A" who) (member-shell who)
                   (lambda () (member-parts who page))
                   :on-event
                   (lambda (event)
                     (destructuring-bind (kind what &optional argument field) event
                       (setf page (trip-event event (put (put (put page :say nil) :own-say nil)
                                                         :typing nil)))
                       (when (eq (getf (live:current-run) :phase) :open)
                         (ecase kind
                           (:input
                            (cond ((equal what "query")
                                   (setf page (put page :query (bounded argument))))
                                  ((equal what "section")
                                   (setf page (put page :section (bounded argument))))
                                  ((equal what "own")
                                   (setf page (put page :own (bounded argument))))
                                  ((equal what "size")
                                   (setf page (put page :size (bounded argument))))
                                  ((equal what "own-section")
                                   (setf page (put page :own-section (bounded argument))))
                                  ((uiop:string-prefix-p "asks-" what)
                                   (type-amount (subseq what 5) (bounded argument)))))
                           (:key (cond ((and (equal field "own") (equal what "Enter")) (add-own))
                                       ((equal field "size")
                                        (if (equal what "Enter")
                                            (save-size)
                                            (setf page (put page :sizing nil))))
                                       ((not (equal field "query")))
                                       ((equal what "Enter") (add-new))
                                       (t (clear))))
                           (:click
                            (let ((item (and argument (live:find-item argument)))
                                  (amount (and argument (amount argument))))
                              (cond
                                ((equal what "add") (add item))
                                ((and (equal what "kind") item)
                                 (clear)
                                 (setf page (put page :kind argument))
                                 (focus (funcall element "gm-search")))
                                ((equal what "back") (clear))
                                ((equal what "new") (add-new))
                                ((equal what "own") (add-own))
                                ((and (equal what "size") item) (ask-size item))
                                ((equal what "save-size") (save-size))
                                ((equal what "close") (setf page (put page :sizing nil)))
                                ((and (equal what "less") amount)
                                 (change #'run:ask argument (run:step-amount amount -1)))
                                ((and (equal what "more") amount)
                                 (change #'run:ask argument (run:step-amount amount 1)))
                                ((and (equal what "drop") amount)
                                 (change #'run:ask argument nil))
                                ((equal what "sign")
                                 (live:change-run #'run:add-person who)
                                 (change #'run:sign (get-universal-time))
                                 (setf (url (location body)) "/grocery"))
                                ((equal what "unsign") (change #'run:unsign))
                                ((equal what "leaving") (setf page (put page :leaving t)))
                                ((equal what "stay") (setf page (put page :leaving nil)))
                                ((and (equal what "leave") (getf page :leaving))
                                 (change #'run:remove-person)
                                 (setf (url (location body)) "/grocery"))))))))))))))))

;;; The final check

(defun reason-text (line &key (tolerance t))
  "Why PLAN-LINE's LINE says to buy what it does; without the safety factor, its
tolerance, unless TOLERANCE."
  (format nil "asked ~A~@[ (~A)~]~@[ · ~A in the kitchen~]~@[ · uses × ~A of what it asks~]~@[ · +~D %~]"
          (amount-text (getf line :asked))
          (and (getf line :who) (who-text (getf line :who)))
          (and (getf line :stock) (amount-text (getf line :stock)))
          (and (/= (getf line :percent) 100)
               (format nil "~,2F" (/ (getf line :percent) 100)))
          (and tolerance (plusp (getf line :tolerance)) (getf line :tolerance))))

(defun reason-html (line open-p)
  "REASON-TEXT, the safety factor a button to change it while OPEN-P."
  (if open-p
      (format nil "~A · <button class='gr-plain gr-safety' data-do='safety' data-arg='~A' aria-label='Change the safety factor'>+~D %</button>"
              (escape-html (reason-text line :tolerance nil)) (getf line :item)
              (getf line :tolerance))
      (escape-html (reason-text line))))

(defun check-parts (page)
  (let* ((run (live:current-run)) (open-p (eq (getf run :phase) :open))
         (lines (if open-p (live:plan) (getf run :lines)))
         (line (and (getf page :open)
                    (find (getf page :open) lines :key (lambda (line) (getf line :item))
                                                  :test #'equal)))
         (waiting (run:waiting run)))
    (list*
     (list "gc-state" :html
           (cond ((not open-p) "The list is final. <button data-do='reopen'>Back to the open list</button>")
                 (waiting (format nil "No initials from ~{~A~^, ~}: what they ask for is not counted here." waiting))
                 (t "Everybody has put their initials.")))
     (list "gc-say" :html (escape-html (or (getf page :say) "")))
     (list "gc-list" :html
           (if lines
               (join-html
                (loop for (section . here) in (by-section lines (lambda (line) (getf line :section)))
                      collect (format nil "<h3>~A</h3>" (escape-html (catalogue:section-name section)))
                      append (loop for line in here
                                   collect (format nil "<div class='gr-item~:[~; gr-counted~]'><span class='gr-what'><b>~A</b><small>~A</small></span><button class='gr-number' data-do='open' data-arg='~A'>~A~@[<small>was ~A</small>~]</button></div>"
                                                   (or (getf line :stock) (getf line :revised))
                                                   (escape-html (getf line :name))
                                                   (reason-html line open-p)
                                                   (getf line :item)
                                                   (escape-html (amount-of (getf line :buy)
                                                                           (getf line :unit)))
                                                   (and (getf line :revised)
                                                        (/= (getf line :revised)
                                                            (getf line :suggested))
                                                        (amount-text (getf line :suggested)))))))
               "<p class='gr-quiet'>Nothing is asked for yet.</p>"))
     (list "gc-start" :html
           (if (and open-p lines)
               "<button class='gr-main' data-do='start'>Finalize grocery list</button>"
               ""))
     (list "gc-more" :class (if open-p "" "gr-none"))
     (list "gc-sheet" :class (if (and open-p line) "gr-sheet gr-up" "gr-sheet"))
     (list "gc-title" :html (escape-html (or (getf line :name) "")))
     (list "gc-wrong" :html (if line (escape-html (or (getf page :say) "")) ""))
     (list "gc-reason" :html (if line (escape-html (reason-text line)) ""))
     (stage-parts "gc"))))

(defparameter *check-shell*
  (format nil "<div class='gr-page'>~A<h1>Final check</h1><div id='gc-stage' role='status'></div><p id='gc-state'></p>
<p class='gr-quiet'>Tap a number to say how much is in the kitchen, or to revise what to buy; tap a percentage to change the safety factor, how much more than the need to get.</p>
<p id='gc-say' class='gr-notice'></p><div id='gc-list'></div>
<div id='gc-more'><h2>Nobody asked, but we need</h2><div class='gr-line'><input type='text' id='gc-extra' data-name='extra' maxlength='60' autocomplete='off' placeholder='Toilet paper'><button data-do='extra'>Add</button></div></div>
<div id='gc-start' class='gr-sign'></div>
<div id='gc-sheet' class='gr-sheet'><div class='gr-sheet-head'><h2 id='gc-title'></h2><button data-do='close' aria-label='Close'>✕</button></div>
<p id='gc-reason' class='gr-quiet'></p>
<div class='gr-line'><label>In the kitchen <input type='text' id='gc-stock' data-name='stock' inputmode='decimal' size='5' autocomplete='off' placeholder='?'></label>
<label>Buy <input type='text' id='gc-buy' data-name='buy' inputmode='decimal' size='5' autocomplete='off'></label>
<label>Safety factor, % <input type='text' id='gc-safety' data-name='safety' inputmode='numeric' size='5' autocomplete='off'></label></div>
<p id='gc-wrong' class='gr-notice'></p>
<div class='gr-buttons'><button class='gr-main' data-do='next'>Save, next item</button><button data-do='save'>Save</button></div>
<p class='gr-quiet'>Leave Buy empty for the amount worked out. The safety factor stays with the item, on later lists too.</p></div></div>" (head-html "Final check")))

(defun on-check (body)
  (let ((page (list :open nil :stock "" :buy "" :safety "" :extra "" :say nil)) (element nil))
    (labels ((say (text) (setf page (put page :say text)))
             (open-item (id &optional (field "gc-stock"))
               (let ((run (live:current-run))
                     (safety (cat (getf (live:find-item id) :tolerance))))
                 (flet ((text (amount) (if amount (amount-text amount) "")))
                   (let ((stock (text (run:stock-of run id)))
                         (buy (text (run:revised-of run id))))
                     (setf page (put (put (put (put page :open id) :stock stock) :buy buy)
                                     :safety safety)
                           (value (funcall element "gc-safety")) safety
                           (value (funcall element "gc-stock")) stock
                           (value (funcall element "gc-buy")) buy)
                     ;; Once the sheet is drawn: what is hidden takes no focus.
                     (post body (lambda () (focus (funcall element field))))))))
             (save ()
               ;; True when what was typed is an amount or nothing.
               (let* ((id (getf page :open))
                      (stock (string-trim " " (getf page :stock)))
                      (buy (string-trim " " (getf page :buy)))
                      (stock-amount (run:parse-amount stock))
                      (buy-amount (run:parse-amount buy))
                      (typed (clog-local:trim (getf page :safety)))
                      (safety (if (string= typed "")
                                  (getf (live:find-item id) :tolerance)
                                  (clog-local:whole-number typed))))
                 (cond ((null id) nil)
                       ((or (and (string/= stock "") (null stock-amount))
                            (and (string/= buy "") (null buy-amount)))
                        (say "An amount is a number such as 2, 1.5 or 1/2.")
                        nil)
                       ((not (and safety (<= safety 100)))
                        (say "The safety factor is a percentage up to 100.")
                        nil)
                       (t (live:change-item id :tolerance safety)
                          (live:change-run #'run:set-stock id stock-amount)
                          (live:change-run #'run:revise id buy-amount)
                          t))))
             (next ()
               (let ((id (getf page :open)))
                 (when (save)
                   (let* ((ids (loop for (nil . here)
                                       in (by-section (live:plan) (lambda (line) (getf line :section)))
                                     append (mapcar (lambda (line) (getf line :item)) here)))
                          (after (second (member id ids :test #'equal))))
                     (if after
                         (open-item after)
                         (setf page (put page :open nil)))))))
             (add-extra ()
               (let ((item (live:new-item (getf page :extra) "other")))
                 (when item
                   (if (getf item :kind-p)
                       (say "Say which: Cheese, brie.")
                       (progn
                         (unless (run:revised-of (live:current-run) (getf item :id))
                           (live:change-run #'run:revise (getf item :id) 4))
                         (setf page (put page :extra "")
                               (value (funcall element "gc-extra")) "")
                         (open-item (getf item :id))))))))
      (setf element
            (open-page
             body "Final check" *check-shell* (lambda () (check-parts page))
             :on-event
             (lambda (event)
               (destructuring-bind (kind what &optional argument field) event
                 (say nil)
                 (ecase kind
                   (:input (let ((key (cdr (assoc what '(("stock" . :stock) ("buy" . :buy)
                                                         ("safety" . :safety)
                                                         ("extra" . :extra))
                                                  :test #'equal))))
                             (when key (setf page (put page key (bounded argument))))))
                   (:key (cond ((equal what "Escape") (setf page (put page :open nil)))
                               ((equal field "extra") (add-extra))
                               (t (next))))
                   (:click
                    (cond ((and (equal what "open") argument
                                (eq (getf (live:current-run) :phase) :open)
                                (live:find-item argument))
                           (open-item argument))
                          ((and (equal what "safety") argument
                                (eq (getf (live:current-run) :phase) :open)
                                (live:find-item argument))
                           (open-item argument "gc-safety"))
                          ((equal what "close") (setf page (put page :open nil)))
                          ((equal what "save") (when (save) (setf page (put page :open nil))))
                          ((equal what "next") (next))
                          ((equal what "extra") (add-extra))
                          ((equal what "reopen") (live:back-to-open))
                          ((equal what "start")
                           (when (live:start-shopping)
                             (setf (url (location body)) "/grocery")))))))))))))

;;; The shopping

(defparameter *shop-top*
  "<div id='gs-join' class='gr-line'></div>"
  "What only the server can do, over the list.")

(defparameter *shop-foot*
  "<div id='gs-late'><h2>Something more</h2><div class='gr-line'><input type='text' id='gs-more' data-name='more' maxlength='60' autocomplete='off' placeholder='Birthday candles'><button data-do='late'>Add</button></div></div>
<div id='gs-finish' class='gr-buttons'></div>"
  "And under it.")

(defun shop-top-parts (run who page)
  "What stands on the shopping page only while there is a server."
  (let* ((shopping-p (eq (getf run :phase) :shopping)) (shoppers (getf run :shoppers))
         (left (count-if-not (lambda (row) (or (getf row :got) (equal (getf row :shop) "none")))
                             (getf run :rows))))
    (list
     (list "gs-join" :html
           (cond ((not shopping-p) "")
                 ((null who)
                  "<input type='text' data-name='join' maxlength='5' size='6' placeholder='Initials' autocapitalize='characters' autocomplete='off'><button class='gr-main' data-do='join'>I am shopping</button>")
                 ((member who shoppers :test #'equal) "")
                 (t (format nil "<button class='gr-main' data-do='join'>~A is shopping too</button>" who))))
     (list "gs-share" :class (if (and shopping-p (rest shoppers)) "" "gr-none"))
     (list "gs-late" :class (if (and shopping-p who) "" "gr-none"))
     (list "gs-finish" :html
           (cond ((not (and shopping-p who)) "")
                 ((getf page :finishing)
                  (format nil "~[Everything is got.~:;~:*~D not got.~] Close this list for good? <button class='gr-main' data-do='finish'>Close it</button><button data-do='stay'>Not yet</button>" left))
                 (t (format nil "~@[<button data-do='leave'>~A is not shopping</button>~]<button data-do='finishing'>The shopping is done</button>"
                            (and (member who shoppers :test #'equal) who))))))))

(defun on-shop (body)
  (let* ((path (request-path body)) (who (local:shopper-in path))
         (page (local:shopping-page)) (extra (list :join "" :more "" :finishing nil))
         (offset (client-timezone-offset body)) (element nil))
    (labels ((environment ()
               (list :path path :now (get-universal-time) :offset offset))
             (state () (run:shopping (live:current-run)))
             (server-parts (parts)
               ;; The browser's own page has the same elements, as gl-.
               (loop for (id kind text) in parts
                     collect (list (format nil "gs~A" (subseq id 2)) kind (or text ""))))
             (parts ()
               (append (server-parts (local:shop-view (state) page (local:shop-data)
                                                      (environment)))
                       (shop-top-parts (live:current-run) who extra)))
             (join ()
               (let ((name (or who (run:read-initials (getf extra :join)))))
                 (when name
                   (live:change-shopping (lambda (state) (run:add-shopper state name)))
                   (unless who
                     (setf (url (location body)) (format nil "/grocery/shop/~A" name))))))
             (late ()
               (let ((item (live:new-item (getf extra :more) "other")))
                 (when (and item who (not (getf item :kind-p)))
                   (live:change-run #'run:add-late item 4 who)
                   (setf extra (put extra :more "")
                         (value (funcall element "gs-more")) ""))))
             (tell () (local-state body (state) :page page :version (local:shop-version)))
             (update (event)
               (live:change-shopping
                (lambda (state)
                  (destructuring-bind (after after-page &rest more)
                      (local:shop-update event state page (local:shop-data) (environment))
                    (declare (ignore more))
                    (setf page after-page)
                    after))))
             (on-event (event)
               (destructuring-bind (kind what &optional argument field) event
                 (cond
                   ((and (eq kind :input) (equal what "join"))
                    (setf extra (put extra :join (bounded argument))))
                   ((and (eq kind :input) (equal what "more"))
                    (setf extra (put extra :more (bounded argument))))
                   ((and (eq kind :key) (equal field "join")) (join))
                   ((and (eq kind :key) (equal field "more")) (when (equal what "Enter") (late)))
                   ((not (eq kind :click)) (update event))
                   ((equal what "join") (join))
                   ((equal what "late") (late))
                   ((equal what "share") (live:share-out))
                   ((equal what "leave")
                    (live:change-shopping (lambda (state) (run:remove-shopper state who))))
                   ((equal what "finishing") (setf extra (put extra :finishing t)))
                   ((equal what "stay") (setf extra (put extra :finishing nil)))
                   ((and (equal what "finish") (getf extra :finishing))
                    (setf extra (put extra :finishing nil))
                    (live:close-run))
                   (t (update event))))))
      (setf element
            (open-page body "Shopping"
                       (local:shop-shell "gs" :top *shop-top*
                                              :buttons "<button id='gs-share' data-do='share'>Share out what is left</button>"
                                              :foot *shop-foot*)
                       #'parts :on-event #'on-event :before-draw #'tell))
      ;; What was ticked while there was no connection.
      (set-on-local body (lambda (base mine age own)
                           (declare (ignore base age own))
                           (live:adopt mine)
                           #'state)))))

;;; Items, and the ways through the shops

(defun items-parts (page)
  (let ((item (and (getf page :open) (live:find-item (getf page :open)))))
    (append
     (list
      (list "gi-say" :html (escape-html (or (getf page :say) "")))
      (list "gi-list" :html
            (join-html
             (loop for (section . here) in (by-section (live:items)
                                                       (lambda (item) (getf item :section)))
                   collect (format nil "<h3>~A</h3>" (escape-html (catalogue:section-name section)))
                   append (loop for item in here
                                unless (getf item :kind-p)
                                  collect (format nil "<div class='gr-item~:[~; gr-hidden~]'><span class='gr-what'><b>~A</b><small>~A</small></span><button data-do='open' data-arg='~A'>Change</button></div>"
                                                  (getf item :hidden)
                                                  (escape-html (getf item :name))
                                                  (escape-html (item-text item))
                                                  (getf item :id))))))
      (list "gi-sheet" :class (if item "gr-sheet gr-up" "gr-sheet"))
      (list "gi-title" :html (escape-html (or (getf item :name) "")))
      (list "gi-hide" :html (if (getf item :hidden) "Offer it again" "Do not offer it any more")))
     (loop for (shop) in catalogue:*shops*
           collect (list (format nil "gi-way-~A" shop) :html
                         (join-html
                          (loop for place in (live:places shop)
                                for n from 0
                                collect (format nil "<div class='gr-item'><span class='gr-what'><b>~A</b></span><button data-do='up' data-arg='~A/~D' aria-label='Earlier'>↑</button><button data-do='down' data-arg='~2:*~A/~D' aria-label='Later'>↓</button></div>"
                                                (escape-html (local::place-text place)) shop n)))))
     (when item
       (list (list "gi-shop" :html
                   (options-html (mapcar (lambda (shop) (list (first shop) (second shop)))
                                         catalogue:*shops*)
                                 (getf item :shop)))
             (list "gi-section" :html (section-options (getf item :section))))))))

(defun item-text (item)
  "What is known of ITEM, on a line."
  (format nil "~@[~A · ~]~A~{ · ~A~}~@[ · +~D %~]~@[ · packs of ~A~]"
          (let ((size (catalogue:size-of item))) (and (string/= size "") size))
          (catalogue:shop-name (getf item :shop))
          (loop for (shop place) in (getf item :places)
                collect (format nil "~A: ~A" (catalogue:shop-name shop) (local::place-text place)))
          (and (plusp (getf item :tolerance)) (getf item :tolerance))
          (and (/= (getf item :pack) 4) (amount-text (getf item :pack)))))

(defparameter *item-fields*
  '(("unit" . :unit) ("tolerance" . :tolerance) ("pack" . :pack) ("shop" . :shop)
    ("section" . :section) ("sams" . :sams) ("meijer" . :meijer))
  "The fields of the items page's sheet; a shop's holds the place there.")

(defparameter *items-shell*
  (format nil "<div class='gr-page'>~A<h1>Items</h1><p id='gi-say' class='gr-notice'></p>
<h2>The way through the shops</h2><p class='gr-quiet'>One of you starts at the top, the other at the bottom. Areas with a name are a best guess: put them in the order of the shop. Aisles are noted while shopping, and come among them.</p>
~{~{<details><summary>~A</summary><div id='gi-way-~A'></div></details>~}~}
<h2>What we buy</h2><div id='gi-list'></div>
<div id='gi-sheet' class='gr-sheet'><div class='gr-sheet-head'><h2 id='gi-title'></h2><button data-do='close' aria-label='Close'>✕</button></div>
<div class='gr-form'><label>One of it is a <input type='text' id='gi-unit' data-name='unit' maxlength='24' autocomplete='off' placeholder='gal, bag of 5'></label>
<label>Get extra, in percent <input type='text' id='gi-tolerance' data-name='tolerance' inputmode='numeric' size='4' autocomplete='off'></label>
<label>Sold in packs of <input type='text' id='gi-pack' data-name='pack' inputmode='decimal' size='4' autocomplete='off'></label>
<label>Look first at <select id='gi-shop' data-name='shop'></select></label>
<label>Section <select id='gi-section' data-name='section'></select></label>
~{~{<label>Aisle at ~A <input type='text' id='gi-at-~A' data-name='~:*~A' maxlength='24' autocomplete='off'></label>~}~}</div>
<div class='gr-buttons'><button class='gr-main' data-do='save'>Save</button><button id='gi-hide' data-do='hide'></button></div></div></div>"
          (head-html "Items &amp; aisles")
          (loop for (id name) in catalogue:*shops* collect (list (escape-html name) id))
          (loop for (id name) in catalogue:*shops* collect (list (escape-html name) id))))

(defun on-items (body)
  (let ((page '()) (element nil))
    (labels ((place (item shop)
               (or (second (assoc shop (getf item :places) :test #'equal)) ""))
             (open-item (item)
               (setf page (list :open (getf item :id)))
               (loop for (id . text) in (list (cons "unit" (catalogue:size-of item))
                                              (cons "tolerance" (cat (getf item :tolerance)))
                                              (cons "pack" (amount-text (getf item :pack)))
                                              (cons "at-sams" (place item "sams"))
                                              (cons "at-meijer" (place item "meijer")))
                     do (setf (value (funcall element (format nil "gi-~A" id))) text)))
             (save ()
               ;; Only the fields that were typed in are in PAGE.
               (let* ((id (getf page :open)) (item (live:find-item id))
                      (tolerance (if (getf page :tolerance)
                                     (clog-local:whole-number (clog-local:trim (getf page :tolerance)))
                                     (getf item :tolerance)))
                      (pack (if (getf page :pack)
                                (run:parse-amount (getf page :pack))
                                (getf item :pack)))
                      (shop (or (getf page :shop) (getf item :shop)))
                      (section (or (getf page :section) (getf item :section))))
                 (cond ((null item) nil)
                       ((not (and tolerance (<= tolerance 100)))
                        (setf page (put page :say "The extra is a percentage up to 100.")))
                       ((not (and pack (plusp pack)))
                        (setf page (put page :say "A pack is a number, such as 1 or 6.")))
                       (t (live:change-item
                           id :unit (tidy-unit (or (getf page :unit) (getf item :unit)))
                              :tolerance tolerance :pack pack
                              :shop (if (assoc shop catalogue:*shops* :test #'equal)
                                        shop (getf item :shop))
                              :section (if (assoc section catalogue:*sections* :test #'equal)
                                           section (getf item :section)))
                          (loop for (shop . key) in '(("sams" . :sams) ("meijer" . :meijer))
                                when (getf page key)
                                  do (live:set-place id shop (getf page key)))
                          (setf page '())))))
             (move (argument delta)
               (destructuring-bind (&optional shop n) (fields (or argument "") "/")
                 (let* ((n (and n (clog-local:whole-number n)))
                        (place (and n (nth n (live:places shop)))))
                   (when place (live:move-place shop place delta))))))
      (setf element
            (open-page
             body "Items" *items-shell* (lambda () (items-parts page))
             :on-event
             (lambda (event)
               (destructuring-bind (kind what &optional argument field) event
                 (declare (ignore field))
                 (setf page (put page :say nil))
                 (ecase kind
                   (:input (let ((key (cdr (assoc what *item-fields* :test #'equal))))
                             (when key (setf page (put page key (bounded argument))))))
                   (:key (if (equal what "Enter") (save) (setf page '())))
                   (:click
                    (cond ((equal what "open")
                           (let ((item (live:find-item argument)))
                             (when item (open-item item))))
                          ((equal what "close") (setf page '()))
                          ((equal what "save") (save))
                          ((equal what "up") (move argument -1))
                          ((equal what "down") (move argument 1))
                          ((equal what "hide")
                           (let ((item (live:find-item (getf page :open))))
                             (when item
                               (live:change-item (getf item :id)
                                                 :hidden (not (getf item :hidden)))
                               (setf page '()))))))))))))))

;;; On paper

(defun line-paper-html (line row)
  (format nil "<li class='~:[~;gr-got~]'><span class='gr-box'>~:[~;✓~]</span> ~A <b>~A</b>~@[ <small>~A</small>~]</li>"
          (getf row :got) (getf row :got)
          (escape-html (getf line :name))
          (escape-html (amount-of (or (getf row :got) (getf line :buy)) (getf line :unit)))
          (and (getf line :who) (escape-html (who-text (getf line :who))))))

(defun list-html (run lines)
  "LINES, to be bought on the list RUN, by shop and by the places there, with a
box to tick each: ticked and with the amount got where RUN says so."
  (join-html
   (loop for (shop items) in (live:orders lines)
         for here = (loop for id in items
                          for line = (find id lines :key (lambda (line) (getf line :item))
                                                    :test #'equal)
                          for row = (run:row-of run id)
                          when (and (plusp (getf line :buy))
                                    (equal shop (cond ((null row) (getf line :shop))
                                                      ((equal (getf row :shop) "none")
                                                       (getf line :shop))
                                                      (t (getf row :shop)))))
                            collect (cons line row))
         when here
           collect (format nil "<h2>~A</h2>" (escape-html (catalogue:shop-name shop)))
           and append
               (loop with before = nil
                     for (line . row) in here
                     for item = (live:find-item (getf line :item))
                     for place = (live:place-of item shop)
                     for under = (if place
                                     (local::place-text place)
                                     (catalogue:section-name (getf line :section)))
                     unless (equal under before)
                       collect (format nil "~@[</ul>~*~]<h3>~A</h3><ul>" before (escape-html under))
                     collect (line-paper-html line row)
                     do (setf before under))
           and collect "</ul>")))

(defun blank-html ()
  "The items on offer as an empty form, as the household's sheet was."
  (join-html
   (loop for (section . here) in (by-section (remove-if (lambda (item) (getf item :hidden))
                                                        (live:items))
                                             (lambda (item) (getf item :section)))
         collect (format nil "<h3>~A</h3><ul>~{~A~}</ul>"
                         (escape-html (catalogue:section-name section))
                         (loop for item in here
                               collect (format nil "<li><span class='gr-box'></span> ~A~@[ <small>(~A)</small>~] <span class='gr-blank~:[~; gr-long~]'></span></li>"
                                               (escape-html (getf item :name))
                                               (size-text item)
                                               (getf item :kind-p)))))))

(defun paper-shell (heading links)
  (format nil "<div class='gr-page gr-paper'>~A<div class='gr-screen gr-buttons'><button class='gr-main' data-do='print'>Print</button>~A</div>
<h1>~A</h1><div id='gp-list' class='gr-columns'></div></div>" (head-html) links heading))

(defun on-paper (body title heading links parts)
  (open-page body title (paper-shell heading links) parts
             :on-event (lambda (event)
                         (when (equal (subseq event 0 2) '(:click "print"))
                           (print-window (window body))))))

(defun on-print (body)
  (if (equal (path-part body 3) "blank")
      (on-paper body "Grocery form" "Grocery list of _______ &nbsp; Next trip is on _____________"
                "<a href='/grocery/print'>The list there is</a>"
                (lambda () (list (list "gp-list" :html (blank-html)))))
      (on-paper body "Grocery list"
                (format nil "Grocery list ~D, ~A" (getf (live:current-run) :number)
                        (day-text (get-universal-time) (client-timezone-offset body)))
                "<a href='/grocery/print/blank'>An empty form</a>"
                (lambda ()
                  (let* ((run (live:current-run))
                         (lines (if (eq (getf run :phase) :open)
                                    (live:plan)
                                    (getf run :lines)))
                         (html (list-html run lines)))
                    (list (list "gp-list" :html
                                (if (string= html "")
                                    "<p class='gr-quiet'>Nothing is asked for yet.</p>"
                                    html))))))))

(defun past-list-html (offset)
  (let ((runs (live:past-runs)))
    (if runs
        (join-html
         (loop for run in runs
               collect (format nil "<div class='gr-item'><a href='/grocery/past/~D'>List ~:*~D, ~A</a><span>~D of ~D got</span></div>"
                               (getf run :number) (day-text (getf run :closed) offset)
                               (count-if (lambda (row) (getf row :got)) (getf run :rows))
                               (length (getf run :rows)))))
        "<p class='gr-quiet'>No list is closed yet.</p>")))

(defun on-past (body)
  (let* ((offset (client-timezone-offset body)) (part (path-part body 3))
         (number (and part (clog-local:whole-number part)))
         (run (and number (live:past-run number))))
    (cond (run
           (on-paper body (format nil "Grocery list ~D" number)
                     (format nil "Grocery list ~D, ~A" number (day-text (getf run :closed) offset))
                     "<a href='/grocery/past'>All past lists</a>"
                     (lambda ()
                       (let ((run (live:past-run number)))
                         (list (list "gp-list" :html (list-html run (getf run :lines))))))))
          ((and part (string/= part ""))
           (no-such-page body "There is no such past list. <a href='/grocery/past'>All past lists</a>"))
          (t (open-page body "Past grocery lists"
                        (format nil "<div class='gr-page'>~A<h1>Past lists</h1><div id='gp-runs'></div></div>"
                                (head-html "Past lists"))
                        (lambda () (list (list "gp-runs" :html (past-list-html offset)))))))))

(defun register-routes ()
  "Serve the grocery pages.  Those with something after their name in the path
need CLOG's :EXTENDED-ROUTING."
  (set-on-new-window 'on-front :path "/grocery")
  (set-on-new-window 'on-member :path "/grocery/for")
  (set-on-new-window 'on-check :path "/grocery/check")
  (set-on-new-window 'on-shop :path "/grocery/shop")
  (set-on-new-window 'on-items :path "/grocery/items")
  (set-on-new-window 'on-print :path "/grocery/print")
  (set-on-new-window 'on-past :path "/grocery/past")
  (local:serve))
