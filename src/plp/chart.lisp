;;;; SPDX-FileCopyrightText: 2026  Ben H. W.<foss@bhw.name>
;;;; SPDX-License-Identifier: AGPL-3.0-or-later

(uiop:define-package #:bhw/plp/chart
  (:use #:common-lisp)
  (:import-from #:bhw/site/layout #:escape-html)
  (:local-nicknames (#:song #:bhw/plp/song))
  (:export #:font-size #:slide-html #:image-url
           #:card-label #:card-html #:chord-line-html #:chart-card-html
           #:chart-font-size
           #:tag-text)
  (:documentation
   "Slides as HTML: on the screen, on the console's cards, and with their
chords on a musician's page; and the sizes of type they are set in, worked
out from their words, as no page runs a script that could measure them."))

(in-package #:bhw/plp/chart)

(defun font-size (lines)
  "The CSS font-size at which LINES fill the screen: the smaller of what
its longest line allows across and what the number of lines allows down.
A letter is taken to be six tenths as wide as it is tall (bold Verdana,
the widest of the stylesheet's faces, averages a little under that), and a
line to take a height and a quarter; the slide is left nine tenths of the
width and seven tenths of the height.  A line of wide letters that is set
longer than that all the same wraps (the stylesheet) and is not cut."
  (let ((characters (max 14 (reduce #'max lines :key #'length :initial-value 0)))
        (count (max 2 (length lines))))
    (format nil "min(~,2Fvw, ~,2Fvh)" (/ 150 characters) (/ 56 count))))

(defun slide-html (slide)
  "The lines of SLIDE as HTML, one div each."
  (format nil "~{<div class='plp-line'>~A</div>~}"
          (mapcar #'escape-html (song:slide-lines slide))))

(defun image-url (name)
  "The address of the waiting image NAME."
  (format nil "/plp-images/~A" name))

(defun card-label (slide)
  "The head of a card of SLIDE: its key, and its name."
  (format nil "<div class='plp-card-label'><kbd>~A</kbd>~A~A</div>"
          (escape-html (song:slide-group slide))
          (escape-html (song:slide-label slide))
          (if (> (song:slide-of slide) 1)
              (format nil " (~D/~D)" (song:slide-part slide) (song:slide-of slide))
              "")))

(defun card-html (slide)
  "The inside of the card of SLIDE: its key and name, and its lines."
  (format nil "~A~A" (card-label slide) (slide-html slide)))

(defun chord-line-html (line chords &key (semitones 0) flats (name #'song:transpose-chord))
  "LINE as HTML with CHORDS, a list of (offset . chord), over it, each
SEMITONES higher: the line is cut where a chord stands, and each piece
carries its chord above it.  NAME gives a chord's name there, as
BHW/PLP/SONG:TRANSPOSE-CHORD."
  (if (null chords)
      (format nil "<div class='plp-line'>~A</div>" (escape-html line))
      (let ((places '()))
        ;; Chords at one place stand side by side.
        (dolist (chord (stable-sort (copy-list chords) #'< :key #'car))
          (let ((at (max 0 (min (car chord) (length line))))
                (name (funcall name (cdr chord) semitones :flats flats)))
            (if (and places (= at (car (first places))))
                (setf (cdr (first places)) (format nil "~A ~A" (cdr (first places)) name))
                (push (cons at name) places))))
        (setf places (nreverse places))
        (with-output-to-string (out)
          (write-string "<div class='plp-line plp-chorded'>" out)
          (when (plusp (car (first places)))
            (format out "<span class='plp-seg'>~A</span>"
                    (escape-html (subseq line 0 (car (first places))))))
          (loop for ((at . name) next) on places
                for text = (subseq line at (if next (car next) (length line)))
                do (format out "<span class='plp-seg'><span class='plp-chord'>~A</span>~A</span>"
                           (escape-html name)
                           (if (string= text "") "&nbsp;" (escape-html text))))
          (write-string "</div>" out)))))

(defun chart-card-html (slide &key (semitones 0) flats (name #'song:transpose-chord))
  "The inside of the card of SLIDE on a musician's page: its key and name,
and its lines with their chords over them (CHORD-LINE-HTML)."
  (format nil "~A~{~A~}"
          (card-label slide)
          (loop with chords = (song:slide-chords slide)
                for line in (song:slide-lines slide)
                collect (chord-line-html line (pop chords)
                                         :semitones semitones :flats flats :name name))))

(defun chart-font-size (slides &key (max-columns 5))
  "The CSS font-size at which the cards of SLIDES (CHART-CARD-HTML) fill a
musician's page without being scrolled, and as a second value the width of a
column of them in em.

The cards stand in columns the browser makes as many of as that width fits,
and no card is cut.  For each number of columns up to MAX-COLUMNS the size
is the smaller of what the page's width allows that many columns and what
its height allows the tallest of them, the cards shared out in order as
evenly as they go; the size is the largest of those, so that a wide page
sets a long song in more columns than a tall one.  A letter is taken to be
half its height wide, a line of words a height and a quarter tall, a line
of chords a height, and the page to leave 96 hundredths of its width and 88
of its height to the cards.  The page running no script, none of
that is measured: a song set too large by it is scrolled."
  (let* ((width (+ 2
                   (* 0.5
                      (reduce #'max
                              (loop for slide in slides
                                    append (loop with chords = (song:slide-chords slide)
                                                 for line in (song:slide-lines slide)
                                                 collect (max (length line)
                                                              (loop for (nil . chord) in (pop chords)
                                                                    sum (1+ (length chord))))))
                              :initial-value 12))))
         (heights (loop for slide in slides
                        collect (+ 2.4
                                   (loop with chords = (song:slide-chords slide)
                                         for nil in (song:slide-lines slide)
                                         sum (if (pop chords) 2.25 1.25)))))
         (count (length heights)))
    (labels ((tallest (heights columns)
               ;; The height of the tallest of COLUMNS columns of HEIGHTS.
               (if (or (= columns 1) (null (rest heights)))
                   (reduce #'+ heights)
                   (loop for rest on heights
                         for sum = (first rest) then (+ sum (first rest))
                         minimize (max sum (if (rest rest)
                                               (tallest (rest rest) (1- columns))
                                               0))))))
      (values
       (format nil "clamp(0.7rem, max(~{min(~,2Fvw, ~,2Fvh)~^, ~}), 2.6rem)"
               (loop for columns from 1 to (max 1 (min max-columns count))
                     append (list (/ 96 (* columns (+ width 1)))
                                  (/ 88 (max 1 (tallest heights columns))))))
       width))))

(defun tag-text (tag)
  "TAG, (category name note), as it is written and offered: mass=Communion."
  (format nil "~(~A~)=~A" (first tag) (second tag)))
