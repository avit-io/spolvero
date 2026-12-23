;;; spolvero-page.el --- The page: what is seen, what a key sends, where the point rests  -*- lexical-binding: t; -*-

;; Package-Requires: ((emacs "30.1") (sinopia "0.1.0"))

;;; Commentary:
;; An application that has a buffer of its own does not write in it.  It says what is on its
;; page, and the page is a value: lines, each made of spans, each span a text with a tone.  A
;; line may have an id, and then it is one the point can rest on; and it may have actions, the
;; keys that hold on it, each with the message it sends.  A message is a value too.
;;
;; The words and the shape are those of Scalpello (affresco/app.bot), where the page is a type
;; of Bottega: a page is (page LINES ANYWHERE), a line (laid ROLE ID SPANS ACTIONS) with ID a
;; maybe, a span (span TONE TEXT), an action (action KEY NAME SENDS).  A page made there is a
;; page here.
;;
;; This file touches nothing.  It says what a page is, by its cards, and the three things a
;; shell asks of one:
;;
;; - what is seen: `spolvero-page-text', and `spolvero-page-edit', the edit from the page that
;;   is in the buffer to the page that should be;
;; - what a key sends: `spolvero-page-sends', on the line the point is on;
;; - where the point rests when the page changes: `spolvero-page-rest'.
;;
;; The point is not in the page, and not in the model.  It is Emacs's, as moving it is; what
;; is said here is on which line it rests, by the id of the line and by nothing else.  If the
;; line is still there the point stays on it.  If it is gone, it rests on the nearest line that
;; was after it and is still there, or else before it.  One thing more is known of a line, by
;; its role: a detail is of the row above it, and when it goes the point is left on its row.
;; Whether a line that moved is the same line is said by whoever gives the ids: the same id,
;; the same line.

;;; Code:

(require 'seq)
(require 'subr-x)
(require 'sinopia-law)
(require 'sinopia-sum)
(require 'sinopia-edit)
(require 'spolvero-lines)

;;;; The cards

(sinopia-defdata spolvero-tone
  (neutral)
  (good)
  (caution)
  (bad)
  (muted))

(sinopia-defdata spolvero-role
  (heading-line)
  (header-line)                         ; the names of the columns of a table
  (row-line)
  (detail-line)
  (note-line))

(defun spolvero-page--list-of (name card)
  "The card NAME of the lists of values of CARD."
  (sinopia-card-of name
                   (lambda (value)
                     (and (proper-list-p value) (seq-every-p (sinopia-card-pred card) value)))
                   (sinopia-gen-list (sinopia-card-gen card))))

(defconst spolvero-page--text
  (sinopia-card-of 'spolvero-text
                   (lambda (value) (and (stringp value) (not (string-search "\n" value))))
                   (sinopia-gen-string "ab è"))
  "A text of a line: a string with no newline in it.")

(defconst spolvero-page--key
  (sinopia-card-of 'spolvero-key
                   (lambda (value) (and (stringp value) (key-valid-p value)))
                   (sinopia-gen-element '("s" "u" "g" "RET" "C-c C-c")))
  "A key, as Emacs writes it: what `key-valid-p' takes.")

(defconst spolvero-page--id
  (sinopia-card-of 'spolvero-id
                   (lambda (value)
                     (or (null value)
                         (and (consp value) (null (cdr value)) (stringp (car value)))))
                   (sinopia-gen-one-of
                    (list (sinopia-gen-element '(nil))
                          (sinopia-gen-map #'list (sinopia-gen-element '("a" "b" "c" "d" "e"))))))
  "The id of a line, a maybe: nil, or a list of the one string.")

(defun spolvero-span (tone text)
  "A stretch of a line, all of one TONE: the list (span TONE TEXT)."
  (list 'span tone text))

(defconst spolvero-span
  (sinopia-data 'spolvero-span
                (list (list 'span (list 'tone spolvero-tone) (list 'text spolvero-page--text)))
                (list #'spolvero-span))
  "The card of a span: a tone, and a text with no newline.")

(defun spolvero-action (key name sends)
  "A KEY, its NAME for who looks, and the message it SENDS.
It is the list (action KEY NAME SENDS)."
  (list 'action key name sends))

(defconst spolvero-action
  (sinopia-data 'spolvero-action
                (list (list 'action (list 'key spolvero-page--key) (list 'name spolvero-page--text)
                            'sends))
                (list #'spolvero-action))
  "The card of an action: a key, its name, and the message it sends, any value.")

(defun spolvero-line (role id spans actions)
  "A line of the page: the list (laid ROLE ID SPANS ACTIONS).
ID is a maybe: nil, or a list of the one string, and then the point can rest on
the line.  ACTIONS are the keys that hold on it."
  (list 'laid role id spans actions))

(defconst spolvero-line
  (sinopia-data 'spolvero-line
                (list (list 'laid
                            (list 'role spolvero-role)
                            (list 'id spolvero-page--id)
                            (list 'spans (spolvero-page--list-of 'spolvero-spans spolvero-span))
                            (list 'actions
                                  (spolvero-page--list-of 'spolvero-actions spolvero-action))))
                (list #'spolvero-line))
  "The card of a line: its role, its id, its spans, its actions.")

(defun spolvero-line-id (line)
  "The id of LINE, a string, or nil if the point cannot rest on it."
  (car (nth 2 line)))

(defun spolvero-line-text (line)
  "The text of LINE, tones aside: its spans, one after the other."
  (apply #'concat (seq-map (lambda (span) (nth 2 span)) (nth 3 line))))

(defun spolvero-page--ids (lines)
  "The ids of LINES, in order: of those that have one."
  (seq-filter #'identity (seq-map #'spolvero-line-id lines)))

(defun spolvero-page--told-apart (lines)
  "LINES, with the id taken from each line that has the id of one before it."
  (reverse
   (car (seq-reduce
         (pcase-lambda (`(,done . ,seen) line)
           (let ((id (spolvero-line-id line)))
             (if (and id (member id seen))
                 (pcase-let ((`(laid ,role ,_ ,spans ,actions) line))
                   (cons (cons (spolvero-line role nil spans actions) done) seen))
               (cons (cons line done) (if id (cons id seen) seen)))))
         lines (cons nil nil)))))

(defconst spolvero-page--lines
  (sinopia-card-of 'spolvero-laid-lines
                   (lambda (value)
                     (and (proper-list-p value)
                          (seq-every-p (sinopia-card-pred spolvero-line) value)
                          (let ((ids (spolvero-page--ids value)))
                            (= (length ids) (length (seq-uniq ids))))))
                   (sinopia-gen-map #'spolvero-page--told-apart
                                    (sinopia-gen-list (sinopia-card-gen spolvero-line))))
  "The lines of a page: no two with the same id.")

(defun spolvero-page (lines anywhere)
  "The page of LINES, with the actions that hold ANYWHERE: (page LINES ANYWHERE)."
  (list 'page lines anywhere))

(defconst spolvero-page
  (sinopia-data 'spolvero-page
                (list (list 'page
                            (list 'lines spolvero-page--lines)
                            (list 'anywhere
                                  (spolvero-page--list-of 'spolvero-actions spolvero-action))))
                (list #'spolvero-page))
  "The card of a page: its lines, no two with the same id, and what holds anywhere.")

(defconst spolvero-page-empty (spolvero-page nil nil)
  "The page with nothing on it: what is in a buffer before anything is written.")

(defconst spolvero-page-cards
  (list spolvero-tone spolvero-role spolvero-span spolvero-action spolvero-line spolvero-page)
  "The cards of what a page is made of.")

;;;; Leaving a page

(defun spolvero-page-lines (page)
  "The lines of PAGE.  What is not a page is refused, as `car' refuses a number."
  (sinopia-case spolvero-page page (lambda (lines _anywhere) lines)))

(defun spolvero-page-anywhere (page)
  "The actions that hold on every line of PAGE.  What is not a page is refused."
  (sinopia-case spolvero-page page (lambda (_lines anywhere) anywhere)))

(defun spolvero-page-ids (page)
  "The ids of the lines of PAGE the point can rest on, from the first to the last."
  (spolvero-page--ids (spolvero-page-lines page)))

(defun spolvero-page-line (page id)
  "The line of PAGE whose id is ID, a string; or nil."
  (seq-find (lambda (line) (equal (spolvero-line-id line) id)) (spolvero-page-lines page)))

;;;; What is seen

(defun spolvero-page-text (page)
  "What is read on PAGE, tones aside: its lines, one under the other."
  (spolvero-lines-text (seq-map #'spolvero-line-text (spolvero-page-lines page))))

(defun spolvero-page-edit (old new &optional paint start)
  "The edit from the page OLD, which is in the buffer, to the page NEW.
PAINT makes of a line the string that is written for it, with no newline: it is
`spolvero-line-text' if not given, and a shell gives one that adds the faces.
The edit is on the text of OLD as PAINT writes it, whose first character is at
START, 1 if not given.  A line that PAINT writes the same, and that stays in
its order, is not touched: see `spolvero-lines-edit'."
  (let ((paint (or paint #'spolvero-line-text)))
    (spolvero-lines-edit (seq-map paint (spolvero-page-lines old))
                         (seq-map paint (spolvero-page-lines new))
                         start)))

;;;; What a key sends

(defun spolvero-page-sends (page id key)
  "The message KEY sends on the line of PAGE whose id is ID: a maybe.
ID is a string, or nil for a line the point cannot rest on.  The actions of the
line come before those of anywhere, and of two with the same key the first
holds.  It is nil if the key sends nothing there, or a list of the message."
  (let ((action (seq-find (lambda (action) (equal (nth 1 action) key))
                          (append (and id (nth 4 (spolvero-page-line page id)))
                                  (spolvero-page-anywhere page)))))
    (and action (list (nth 3 action)))))

(defun spolvero-page-holds (page id)
  "The actions that hold on the line of PAGE whose id is ID, each key once.
ID is a string, or nil for a line the point cannot rest on.  They are those of
the line, and then those of anywhere whose key the line does not have: what
`spolvero-page-sends' looks at, for whoever shows the keys to a person."
  (seq-uniq (append (and id (nth 4 (spolvero-page-line page id)))
                    (spolvero-page-anywhere page))
            (lambda (one other) (equal (nth 1 one) (nth 1 other)))))

;;;; Where the point rests

(defun spolvero-page--row-of (page id)
  "The id of the row the line ID of PAGE is a detail of: a maybe.
A detail is of the nearest row above it.  It is nil if the line is no detail,
if no row is above it, or if the point cannot rest on that row."
  (let* ((lines (spolvero-page-lines page))
         (place (seq-position lines id (lambda (line id) (equal (spolvero-line-id line) id))))
         (role (lambda (line) (car (nth 1 line)))))
    (and place
         (eq (funcall role (nth place lines)) 'detail-line)
         (let ((row (seq-find (lambda (line) (eq (funcall role line) 'row-line))
                              (reverse (seq-take lines place)))))
           (and row (spolvero-line-id row) (list (spolvero-line-id row)))))))

(defun spolvero-page-rest (old new id)
  "The id of the line of NEW the point rests on, if it rested on ID in OLD.
It is a maybe.  If NEW has a line with ID, it is that one.  Otherwise, if it
was a detail and NEW still has its row, the row: the details are of the row
above them.  Otherwise the nearest line after it in OLD that NEW still has; or
the nearest before it; or, if none is left, the first line of NEW the point can
rest on.  It is nil only if NEW has no line the point can rest on."
  (let* ((olds (spolvero-page-ids old))
         (news (spolvero-page-ids new))
         (place (seq-position olds id))
         (found (seq-find (lambda (candidate) (member candidate news))
                          (append (list id)
                                  (spolvero-page--row-of old id)
                                  (and place (nthcdr (1+ place) olds))
                                  (and place (reverse (seq-take olds place)))
                                  news))))
    (and found (list found))))

(provide 'spolvero-page)
;;; spolvero-page.el ends here
