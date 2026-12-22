;;; spolvero-layout.el --- The components: what is on a page, and not where  -*- lexical-binding: t; -*-

;; Package-Requires: ((emacs "30.1") (sinopia "0.1.0"))

;;; Commentary:
;; A page is lines already laid out: every space is in it.  An application that wrote pages
;; would count spaces by hand, and count them again when a longer name came from the world.
;; Here it says what is on its page, and the layout says where.
;;
;; There are three floors, and an application lives on the first.
;;
;;   components   what the application writes: a heading, a note, a table of entries, each with
;;                its cells and, for the open one, its details; a section, with what is in it
;;                when it is open.  Every cell has a tone.  No widths, no spaces.
;;   geometry     here, once: from the components to the lines of the page.  The width of a
;;                column is that of its widest cell, whatever comes from the world.
;;   paint        in the shell, once: each tone its face, each line its keys.
;;
;; A component is a value, and a function from data to a piece of layout: it has no state of
;; its own and no loop of its own.  Which entry is open, and which sections, is the
;; application's to remember, in its model.
;;
;; The words, the shape and the geometry are those of Scalpello (affresco/layout.bot), and its
;; two examples are in the tests as they are there.  The section is of here: a line the point
;; can rest on, and under it, if it is open, other components.

;;; Code:

(require 'seq)
(require 'subr-x)
(require 'sinopia-law)
(require 'sinopia-sum)
(require 'spolvero-page)

;;;; Components

(defun spolvero-plain (text)
  "A span of TEXT with no tone of its own: (span (neutral) TEXT)."
  (spolvero-span (spolvero-tone-neutral) text))

(defun spolvero-layout--list-of (name card)
  "The card NAME of the lists of values of CARD.
They are generated a third of the size: a layout is lists in lists in lists,
and at the size of each it would be large, and slow to make."
  (sinopia-card-of name
                   (lambda (value)
                     (and (proper-list-p value) (seq-every-p (sinopia-card-pred card) value)))
                   (lambda (seed size)
                     (sinopia-gen-run (sinopia-gen-list (sinopia-card-gen card)) seed (/ size 3)))))

(defconst spolvero-layout--cells (spolvero-layout--list-of 'spolvero-cells spolvero-span)
  "The cells of a line: a list of spans.")

(defconst spolvero-layout--actions (spolvero-layout--list-of 'spolvero-actions spolvero-action)
  "The keys that hold on a line: a list of actions.")

(defconst spolvero-layout--id
  (sinopia-card-of 'spolvero-item-id #'stringp (sinopia-gen-element '("a" "b" "c" "d" "e" "f")))
  "The id of an item: a string.")

(defun spolvero-item (id cells actions)
  "A line of cells the point can rest on: (item ID CELLS ACTIONS).
ID is a string, CELLS a list of spans, ACTIONS the keys that hold there."
  (list 'item id cells actions))

(defconst spolvero-item
  (sinopia-data 'spolvero-item
                (list (list 'item
                            (list 'id spolvero-layout--id)
                            (list 'cells spolvero-layout--cells)
                            (list 'actions spolvero-layout--actions)))
                (list #'spolvero-item))
  "The card of an item: its id, its cells, its actions.")

(defun spolvero-entry (item details)
  "An entry of a table: (entry ITEM DETAILS).
ITEM is its own line, DETAILS the items that appear below it when it is the
open one."
  (list 'entry item details))

(defconst spolvero-entry
  (sinopia-data 'spolvero-entry
                (list (list 'entry
                            (list 'item spolvero-item)
                            (list 'details (spolvero-layout--list-of 'spolvero-items spolvero-item))))
                (list #'spolvero-entry))
  "The card of an entry: its item, and its details.")

(defconst spolvero-layout--opened
  (sinopia-card-of 'spolvero-opened
                   (lambda (value)
                     (or (null value)
                         (and (consp value) (null (cdr value)) (stringp (car value)))))
                   (sinopia-gen-one-of
                    (list (sinopia-gen-element '(nil))
                          (sinopia-gen-map #'list (sinopia-card-gen spolvero-layout--id)))))
  "Which entry of a table is open, a maybe: nil, or a list of its id.")

(defconst spolvero-layout--blocks
  (sinopia-card-of 'spolvero-blocks
                   (lambda (value)
                     (and (proper-list-p value) (seq-every-p #'spolvero-layout--block-p value)))
                   ;; Smaller as they nest, and none at the bottom: a section is in a section.
                   (lambda (seed size)
                     (and (> size 0)
                          (sinopia-gen-run (sinopia-gen-list (spolvero-layout--gen-block))
                                           seed (/ size 3)))))
  "Components, one under the other: a list of blocks.")

(sinopia-defdata spolvero-block
  (heading (span spolvero-span))
  (note (span spolvero-span))
  ;; The names of the columns (none, if they need none), the entries, and which one is open.
  (table (names spolvero-layout--cells)
         (entries (spolvero-layout--list-of 'spolvero-entries spolvero-entry))
         (opened spolvero-layout--opened))
  ;; A line the point can rest on, and under it, if OPEN is not nil, the components in it.
  (section (item spolvero-item) open (blocks spolvero-layout--blocks)))

(defun spolvero-layout--block-p (value)
  "Whether VALUE is a block."
  (funcall (sinopia-card-pred spolvero-block) value))

(defun spolvero-layout--gen-block ()
  "A generator of blocks."
  (lambda (seed size) (sinopia-gen-run (sinopia-card-gen spolvero-block) seed size)))

(defun spolvero-layout (blocks anywhere)
  "What is on a page: (layout BLOCKS ANYWHERE).
BLOCKS are its components, one under the other, and ANYWHERE the keys that hold
on every line."
  (list 'layout blocks anywhere))

(defconst spolvero-layout
  (sinopia-data 'spolvero-layout
                (list (list 'layout
                            (list 'blocks spolvero-layout--blocks)
                            (list 'anywhere spolvero-layout--actions)))
                (list #'spolvero-layout))
  "The card of a layout: its blocks, and what holds anywhere.")

(defconst spolvero-layout-cards
  (list spolvero-item spolvero-entry spolvero-block spolvero-layout)
  "The cards of what a layout is made of.")

;;;; What is open

(defun spolvero-layout-toggle (id opened)
  "Which entry of a table is open after ID is asked for, if OPENED was: a maybe.
Opening what is open closes it; opening another closes the first."
  (if (equal opened (list id)) nil (list id)))

(defun spolvero-layout-toggled (id open)
  "The ids of the sections that are open after ID is asked for, if OPEN were.
One that was open is closed, one that was closed is open, and the others stay."
  (if (member id open) (remove id open) (cons id open)))

;;;; Geometry

(defconst spolvero-layout-gap 2
  "How many spaces are between a column and the next.")

(defconst spolvero-layout-indent "    "
  "What the details of an entry begin with.")

(defun spolvero-layout--lengths (cells)
  "How wide the text of each of CELLS is."
  (seq-map (lambda (cell) (string-width (nth 2 cell))) cells))

(defun spolvero-layout--widen (widths others)
  "Column by column, the wider of WIDTHS and OTHERS; the longer brings its own."
  (cond ((null widths) others)
        ((null others) widths)
        (t (cons (max (car widths) (car others))
                 (spolvero-layout--widen (cdr widths) (cdr others))))))

(defun spolvero-layout--widths (items)
  "The width of each column of ITEMS: that of its widest cell."
  (seq-reduce (lambda (widths item)
                (spolvero-layout--widen widths (spolvero-layout--lengths (nth 2 item))))
              items nil))

(defun spolvero-layout--fill (widths cells)
  "CELLS, each but the last filled up to its column of WIDTHS, and the gap.
The last ends where it ends.  A filled cell keeps its tone."
  (seq-map-indexed
   (lambda (cell index)
     (pcase-let ((`(span ,tone ,text) cell))
       (if (= index (1- (length cells)))
           cell
         (spolvero-span tone
                        (concat text
                                (make-string (+ spolvero-layout-gap
                                                (- (or (nth index widths) 0) (string-width text)))
                                             ?\s))))))
   cells))

(defun spolvero-layout--details (items)
  "The lines of ITEMS, the details of an entry.
They are a small table of their own, indented."
  (let ((widths (spolvero-layout--widths items)))
    (seq-map (pcase-lambda (`(item ,id ,cells ,actions))
               (spolvero-line (spolvero-role-detail-line) (list id)
                              (cons (spolvero-plain spolvero-layout-indent)
                                    (spolvero-layout--fill widths cells))
                              actions))
             items)))

(defun spolvero-layout--table (names entries opened)
  "The lines of a table: the NAMES of its columns, if any, then its ENTRIES.
Under the entry whose id is in OPENED, a maybe, are its details."
  (let ((widths (spolvero-layout--widen (spolvero-layout--widths (seq-map #'cadr entries))
                                        (spolvero-layout--lengths names))))
    (append
     ;; The names of the columns are a line of their own, as wide as the columns they name.
     (and names (list (spolvero-line (spolvero-role-header-line) nil
                                     (spolvero-layout--fill widths names) nil)))
     (seq-mapcat (pcase-lambda (`(entry (item ,id ,cells ,actions) ,details))
                   (cons (spolvero-line (spolvero-role-row-line) (list id)
                                        (spolvero-layout--fill widths cells) actions)
                         (and (equal opened (list id)) (spolvero-layout--details details))))
                 entries))))

(defun spolvero-layout--lines (blocks)
  "The lines of BLOCKS, one under the other."
  (seq-mapcat
   (lambda (block)
     (pcase-exhaustive block
       (`(heading ,span) (list (spolvero-line (spolvero-role-heading-line) nil (list span) nil)))
       (`(note ,span) (list (spolvero-line (spolvero-role-note-line) nil (list span) nil)))
       (`(table ,names ,entries ,opened) (spolvero-layout--table names entries opened))
       (`(section (item ,id ,cells ,actions) ,open ,inside)
        (cons (spolvero-line (spolvero-role-heading-line) (list id)
                             (spolvero-layout--fill (spolvero-layout--lengths cells) cells)
                             actions)
              (and open (spolvero-layout--lines inside))))))
   blocks))

(defun spolvero-layout-page (layout)
  "The page of LAYOUT: from what an application wrote to the lines a shell writes.
What is not a layout is refused, as `car' refuses a number.  That no two lines
have the same id is asked by who leaves the page, as of any page."
  (sinopia-case spolvero-layout layout
                (lambda (blocks anywhere)
                  (spolvero-page (spolvero-layout--lines blocks) anywhere))))

(provide 'spolvero-layout)
;;; spolvero-layout.el ends here
