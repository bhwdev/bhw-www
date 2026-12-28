;;;; SPDX-FileCopyrightText: 2026  Ben H. W.<foss@bhw.name>
;;;; SPDX-License-Identifier: AGPL-3.0-or-later

(uiop:define-package #:bhw/grocery/catalogue
  (:use #:common-lisp)
  (:import-from #:alexandria #:ensure-list)
  (:export #:*sections* #:section-name #:section-tolerance
           #:*shops* #:*first-shop* #:shop-name
           #:slug #:word-weight #:size-of
           #:make-item #:printed-items)
  (:documentation
   "What the household's printed grocery sheet had on it, as the items a new
store starts with; the sections it had them in; and the shops.

An item is a plist:
  :ID         its name as a slug
  :NAME       \"Milk, 2%\": what the sheet had as variants are items
  :UNIT       what one of it is, \"bag of 5\", or \"\"
  :SECTION    the id of a section
  :SHOP       the id of the shop where it is looked for first
  :PLACES     a list of (shop place), where it stands in the shops
  :TOLERANCE  how much more than is wanted to get, in percent
  :PACK       how many it is sold by, in quarters of one
  :MISSES     on how many trips running the first shop has not had it
  :HIDDEN     true when it is not offered
  :KIND-P     true for what the sheet said to specify: not an item to ask
              for but a kind of them, of which \"Ice cream, vanilla\" is one"))

(in-package #:bhw/grocery/catalogue)

(defparameter *sections*
  '(("produce" "Fruits & veggies" 10)
    ("dairy" "Dairy" 10)
    ("meat" "Meats & deli" 10)
    ("bread" "Bread" 10)
    ("frozen" "Frozen" 10)
    ("household" "Household supplies" 0)
    ("preserved" "Preserved food" 10)
    ("other" "Other" 10))
  "The sheet's sections, in its order, and one for what fits none: (id name
tolerance).")

(defun section-name (id)
  (or (second (assoc id *sections* :test #'equal)) "Other"))

(defun section-tolerance (id)
  (or (third (assoc id *sections* :test #'equal)) 10))

(defparameter *shops*
  '(("sams" "Sam's Club" "https://www.samsclub.com/s/"
     "31020 John R Rd, Madison Heights, MI 48071")
    ("meijer" "Meijer" "https://www.meijer.com/shopping/search.html?text="
     "1005 E 13 Mile Rd, Madison Heights, MI 48071"))
  "The shops in the order they are gone to: (id name search address), SEARCH the
address on the web that a search follows, and ADDRESS where the shop is.")

(defparameter *first-shop* (first (first *shops*)))

(defun shop-name (id)
  (or (second (assoc id *shops* :test #'equal)) ""))

(defun slug (name)
  "NAME in lowercase letters and digits, with a hyphen for whatever is between
them: \"milk-2\"."
  (string-trim "-" (with-output-to-string (out)
                     (loop with gap = nil
                           for char across (string-downcase name)
                           do (cond ((or (char<= #\a char #\z) (char<= #\0 char #\9))
                                     (when gap (write-char #\- out))
                                     (setf gap nil)
                                     (write-char char out))
                                    (t (setf gap t)))))))

(defun word-weight (word slug)
  "How much WORD says of what is called SLUG, or NIL when it is not in it, alone
or in the plural: \"nut\" is in \"nuts-unsalted\" and not in \"hazelnut-spread\".
A word that SLUG starts with says the most, then the longest."
  (let ((word (slug word)) (name (format nil "-~A-" slug)))
    (loop for form in (list word (format nil "~As" word) (format nil "~Aes" word))
          for at = (search (format nil "-~A-" form) name)
          when at return (+ (length word) (if (zerop at) 1000 0)))))

(defparameter *sizes*
  '(("bag" "carrot" "potato" "spinach" "frozen" "chicken nugget" "chicken bite" "french fries"
     "coffee" "chip" "tortilla chip" "chocolate chip" "cranberry" "cranberries" "flour" "nut"
     "peanut" "oat" "raisin" "seed" "sugar" "rice" "pretzel" "popcorn")
    ("bottle" "bleach" "soap" "detergent" "cleaner" "honey" "hot sauce" "ketchup" "mustard"
     "salad dressing" "oil" "juice" "sriracha" "vinegar" "syrup" "wine")
    ("box" "butter" "hamburger patties" "pizza" "waffle" "ziplock bag" "swiffer" "cereal"
     "cracker" "granola bar" "tea" "pasta")
    ("bunch" "celery")
    ("can" "coconut milk" "canned" "soup" "tuna")
    ("carton" "cream" "almond milk" "broth")
    ("case" "beer" "pop" "water")
    ("head" "lettuce")
    ("jar" "hazelnut spread" "mayonnaise" "salsa" "jam" "olive" "pasta sauce" "peanut butter"
     "pickle" "spice")
    ("loaf" "bread")
    ("pack" "kiwi" "tomato" "cheese" "bacon" "fajita meat" "hot dog" "sandwich meat" "bagel"
     "bun" "naan" "tortilla wrap" "lighter" "napkin" "cookie")
    ("tub" "cream cheese" "sour cream" "yogurt" "ice cream")
    ("whole one" "watermelon"))
  "What things come in: (size word ...).  They say no weights or measures, which
nobody has noted.")

(defun size-of (item)
  "What one of ITEM is, \"gal\" or \"bag of 5\": its :UNIT, once somebody has said
it, or else a guess after its name, as BHW/GROCERY/AREAS makes of where it stands;
\"\" when there is none."
  (let ((unit (getf item :unit)) (slug (slug (getf item :name))) (best "") (most 0))
    (if (string/= unit "")
        unit
        (loop for (size . words) in *sizes*
              do (dolist (word words)
                   (let ((weight (word-weight word slug)))
                     (when (and weight (> weight most))
                       (setf best size most weight))))
              finally (return best)))))

(defun make-item (name section &key (unit "") kind-p id)
  (list :id (or id (slug name)) :name name :unit unit :section section
        :shop *first-shop* :places '() :tolerance (section-tolerance section)
        :pack 4 :misses 0 :hidden nil :kind-p kind-p))

(defparameter *printed*
  '(("produce"
     (("Apples" "bag") "ambrosia" "gala" "fuji") ("Avocados" "bag of 5")
     (("Bananas" "bunch") "ripe" "green") ("Carrots" "baby" "full size") "Celery"
     ("Cucumbers" "pack of 3") (("Grapes" "box") "red" "green") "Kiwis, green"
     "Lettuce" ("Onions" "big bag") ("Oranges" "big bag") ("Lemons" "big bag")
     (("Peppers" "bag of 6") "green" "colored") "Potatoes" "Spinach" "Tomatoes"
     "Watermelon")
    ("dairy"
     ("Butter" "salted" "unsalted") ("Cheese" "cheddar" "mozzarella" "feta" "pepper jack")
     ("Cheese" :specify) "Cream, half-and-half" "Cream cheese"
     (("Milk" "gal") "1%" "2%" "whole") "Almond milk" "Sour cream"
     ("Greek yogurt" :specify))
    ("meat"
     "Bacon" "Chicken fajita meat" ("Eggs" "large box") "Hot dogs" ("Hummus" "big pack")
     ("Sandwich meat" :specify))
    ("bread"
     ("Bagels" :specify) ("Bread" "whole wheat" "white") ("Buns" "hamburger" "hot dog")
     "Naans" ("Tortilla wraps" "flour" "corn"))
    ("frozen"
     ("Frozen berries" "blueberries" "raspberries" "mangos" "strawberries" "peaches")
     "Chicken nuggets" ("Chicken bites" :specify) ("French fries" :specify)
     "Hamburger patties" ("Ice cream" :specify) ("Pizza" :specify)
     ("Frozen vegetables" :specify) "Waffles")
    ("household"
     "BBQ lighters" "Bleach" "Dish soap"
     (("Garbage bags" "box") "white 13 gal" "black 39 gal" "transparent 45 gal")
     ("Laundry detergent" "Tide regular scented" "Woolite") "Multi-purpose cleaner"
     "Napkins" ("Paper towel" "big pkg") ("Tissue boxes" "big pkg") "Toilet cleaner bottles"
     ("Toilet paper" "big pkg") "Window cleaner"
     ("Ziplock bags" "snack" "sandwich" "quart" "large") ("Swiffer" "dry" "wet"))
    ("preserved"
     ("Beer" :specify) ("Cereal" :specify) ("Coffee" :specify) ("Chips" :specify)
     "Tortilla chips" "Chocolate chips" "Coconut milk" ("Cookies" :specify)
     ("Crackers" :specify) "Cranberries, dried" ("Flour" :specify)
     ("Granola bars" "oats & honey" "almonds" "peanut butter & chocolate protein")
     "Hazelnut spread" "Honey" "Hot sauce" "Ketchup" "Mayonnaise" "Mustard"
     ("Salad dressing" :specify) "Salsa" ("Jam" "strawberry" "raspberry")
     ("Nuts, unsalted" "pecans" "walnuts" "almonds" "mixed") ("Peanuts" "unsalted" "salted")
     ("Oats" :specify) ("Oil" "olive" "vegetable" "canola")
     ("Olives" "green stuffed with red pepper" "kalamata") ("Olives" :specify) "Pasta sauce"
     ("Peanut butter" "natural" "regular") "Pickles" ("Pop" "Coke" "Coke Zero")
     ("Pop" :specify) ("Juice" "apple" "orange") "Raisins" ("Seeds" "sunflower" "pumpkin")
     ("Canned beans" :specify) "Canned beets" ("Soup" :specify) ("Spices" :specify)
     "Sriracha" "Sugar" ("Tea" :specify) "Tuna" ("Vinegar" :specify)))
  "The sheet by section.  An entry is a name; (name :SPECIFY), a kind; (name
unit) where the unit starts with what things come in (*CONTAINERS*); or (name
variant ...), its name perhaps (name unit) for all of them.")

(defparameter *containers* '("bag" "pack" "big" "large box" "box" "bunch" "gal"))

(defun unit-p (text)
  (some (lambda (container) (uiop:string-prefix-p container text)) *containers*))

(defun entry-items (entry section)
  (destructuring-bind (head &rest more) (ensure-list entry)
    (destructuring-bind (name &optional (unit "")) (ensure-list head)
      (cond ((null more) (list (make-item name section :unit unit)))
            ((eq (first more) :specify)
             (list (make-item name section :kind-p t :id (format nil "~A-kind" (slug name)))))
            ((and (null (rest more)) (unit-p (first more)))
             (list (make-item name section :unit (first more))))
            (t (loop for variant in more
                     collect (make-item (format nil "~A, ~A" name variant) section
                                        :unit unit)))))))

(defun printed-items ()
  "The items of the sheet, in its order."
  (loop for (section . entries) in *printed*
        append (loop for entry in entries append (entry-items entry section))))
