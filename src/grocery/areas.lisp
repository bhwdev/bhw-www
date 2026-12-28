;;;; SPDX-FileCopyrightText: 2026  Ben H. W.<foss@bhw.name>
;;;; SPDX-License-Identifier: AGPL-3.0-or-later

(uiop:define-package #:bhw/grocery/areas
  (:use #:common-lisp)
  (:local-nicknames (#:catalogue #:bhw/grocery/catalogue))
  (:export #:*areas* #:area-names #:area-p #:area-of #:with-areas)
  (:documentation
   "Where things stand in the shops until a shopper has noted it: a best guess,
as areas with a name, in the order one comes by them from the near end of the
shop to the far one.  They have no aisle numbers, as neither shop publishes any.

Meijer's are after the one map of a Meijer that is published, of its shop in
Coldwater, Michigan, in 2012 (http://www.mycoldwater.com/meijer_map.html);
Sam's Club's are how its clubs are laid out as a rule.  The household puts them
in the order of its own shops on /grocery/items, and an aisle noted while
shopping goes before the guess (BHW/GROCERY/LIVE:PLACE-OF)."))

(in-package #:bhw/grocery/areas)

(defparameter *areas*
  '(("sams"
     ("Cleaning & laundry" ("household")
      "bleach" "soap" "detergent" "cleaner" "swiffer" "lighter" "sponge")
     ("Paper & bags" ()
      "garbage bag" "ziplock bag" "napkin" "paper towel" "tissue" "tissue box" "toilet paper"
      "paper plate" "foil" "plastic wrap")
     ("Drinks" () "beer" "wine" "pop" "juice" "water" "sports drink")
     ("Coffee, tea & cereal" ()
      "coffee" "tea" "cereal" "oat" "granola bar" "pancake mix" "syrup")
     ("Snacks" ()
      "chip" "tortilla chip" "cookie" "cracker" "nut" "peanut" "raisin" "cranberry"
      "cranberries" "seed" "popcorn" "candy" "candies" "pretzel")
     ("Not sure where" ("other"))
     ("Pantry" ("preserved")
      "chocolate chip" "coconut milk" "peanut butter" "canned bean" "canned beet")
     ("Bread" ("bread") "bread" "bagel" "bun" "naan" "tortilla wrap" "cake" "muffin")
     ("Freezers" ("frozen") "frozen" "ice cream" "waffle" "pizza" "chicken nugget" "french fries")
     ("Dairy coolers" ("dairy") "egg" "almond milk")
     ("Meat & deli" ("meat"))
     ("Produce" ("produce")))
    ("meijer"
     ("Produce" ("produce"))
     ("Deli & bakery" ("bread") "hummus" "sandwich meat" "bagel" "bun" "naan" "bread" "cake")
     ("Meat" ("meat"))
     ("Freezers" ("frozen") "frozen" "ice cream" "waffle" "pizza" "chicken nugget" "french fries")
     ("Beer & water" () "beer" "water")
     ("Pop & nuts" () "pop" "nut" "peanut" "sports drink")
     ("Coffee, tea & wine" () "coffee" "tea" "wine" "cocoa")
     ("Chips & juice" () "chip" "tortilla chip" "juice" "pretzel")
     ("Cereal & spreads" ()
      "cereal" "oat" "granola bar" "honey" "peanut butter" "jam" "hazelnut spread" "syrup"
      "pancake mix" "popcorn" "candy" "candies")
     ("Soup, beans & cookies" ()
      "soup" "canned bean" "tuna" "broth" "cookie" "cracker")
     ("Condiments" ("preserved")
      "ketchup" "mayonnaise" "mustard" "salad dressing" "pickle" "olive" "vinegar" "hot sauce"
      "canned beet" "rice")
     ("Pasta & salsa" () "pasta" "pasta sauce" "salsa" "tortilla wrap" "sriracha")
     ("Not sure where" ("other"))
     ("Baking, spices & oil" ()
      "chocolate chip" "flour" "sugar" "spice" "oil" "raisin" "cranberry" "cranberries" "seed"
      "coconut milk")
     ("Cleaning & laundry" ("household")
      "bleach" "soap" "detergent" "cleaner" "swiffer" "lighter" "sponge")
     ("Dairy & eggs" ("dairy") "egg" "almond milk")
     ("Paper & bags" ()
      "garbage bag" "ziplock bag" "napkin" "paper towel" "tissue" "tissue box" "toilet paper"
      "paper plate" "foil" "plastic wrap" "light bulb")))
  "The areas of each shop, from the near end to the far one: (name sections
word ...).  An item is in the area with the longest of the words that its name
has, those it starts with first; else in the one its section is given to.")

(defun shop-areas (shop) (cdr (assoc shop *areas* :test #'equal)))

(defun area-names (shop) (mapcar #'first (shop-areas shop)))

(defun area-p (shop place) (and (member place (area-names shop) :test #'equal) t))

(defun word-weight (word slug)
  "How much WORD says of what is called SLUG, or NIL when it is not in it, alone
or in the plural: \"nut\" is in \"nuts-unsalted\" and not in \"hazelnut-spread\"."
  (let ((word (catalogue:slug word)) (name (format nil "-~A-" slug)))
    (loop for form in (list word (format nil "~As" word) (format nil "~Aes" word))
          for at = (search (format nil "-~A-" form) name)
          when at return (+ (length word) (if (zerop at) 1000 0)))))

(defun area-of (item shop)
  "The area of SHOP where ITEM, a plist of BHW/GROCERY/CATALOGUE's, should
stand; NIL for no shop of ours."
  (let ((slug (catalogue:slug (getf item :name))) (best nil) (most 0))
    (loop for (name nil . words) in (shop-areas shop)
          do (dolist (word words)
               (let ((weight (word-weight word slug)))
                 (when (and weight (> weight most))
                   (setf best name most weight)))))
    (or best
        (first (find-if (lambda (area) (member (getf item :section) (second area) :test #'equal))
                        (shop-areas shop)))
        (first (find-if (lambda (area) (member "other" (second area) :test #'equal))
                        (shop-areas shop))))))

(defun with-areas (shop places)
  "PLACES, the places of SHOP in order, with those of its areas that are not
among them: each after the one before it."
  (let ((all (copy-list places)) (before nil))
    (dolist (name (area-names shop) all)
      (unless (member name all :test #'equal)
        (let ((at (if before (1+ (position before all :test #'equal)) 0)))
          (setf all (append (subseq all 0 at) (list name) (nthcdr at all)))))
      (setf before name))))
