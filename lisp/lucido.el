;;; lucido.el --- The language a view is written in: a page as a tree of nodes  -*- lexical-binding: t; -*-

;; Package-Requires: ((emacs "30.1"))

;;; Commentary:
;; In fresco the drawing is traced on a sheet, the lucido, and it is that sheet the spolvero
;; takes to the wall.  Here a lucido is what a view gives: a tree of nodes that says what is
;; on a page.
;;
;; It is richer than the text written of it.  It knows what each thing is, whose it is, what a
;; key does there, and what is under a fold that is closed.  The text is made of it
;; (`lucido-render') and has lost all that: so what one asks - what is on this line, which
;; keys hold here - is asked of the lucido, never of the text.
;;
;; A node is (TAG ATTRIBUTES . CHILDREN), the shape Emacs has for HTML (dom.el), and a text is
;; a string.  The nodes are few, one for each thing the writing has to know how to do:
;;
;;   a string  a text, on one line
;;   span      a stretch of a line: it means something, or one acts on it
;;   line      a line
;;   row       a line made of cells, in the columns of the table it is in
;;   stack     nodes one under the other
;;   fold      a head, a line or a row, and a body under it that opens and closes
;;   table     what is in it is in columns: its rows, however deep, but not those of a
;;             table inside it
;;
;; A span, a line and a row hold texts and spans; a stack, a fold and a table hold the others.
;; The attributes are of every node: `id', what the node is, a value of who writes the view;
;; `class', what it means, a symbol; `on', the keys that hold on it and in it; `open', of a
;; fold, how it starts; `columns', of a table, the names of its columns.
;;
;; A node is found by its path: from the root, the id of each node, or its place among its
;; siblings if it has none.
;;
;; The text is a function of the lucido alone, and has all that the lucido says: what is under
;; a closed fold is written too.  How it is seen is not done by changing the text.  Each line
;; says how deep it is, and under which folds: who shows it draws it further in, and hides it
;; when one of those folds is closed, with what Emacs has for that.  Whether a fold is open is
;; of how one is looking, not of the lucido: a person opens and closes, and that is kept
;; apart, by path (LOOKING).  `lucido-seen' says what one sees, for who has no window.

;;; Code:

(require 'seq)
(require 'subr-x)

(defconst lucido-tags '(span line row stack fold table)
  "The nodes there are.")

(defconst lucido-attributes '(id class on open columns)
  "The attributes there are.")

(defconst lucido-indent 2
  "How many columns further in a line is drawn for each fold it is under.
It is of how a lucido is seen: no line has these columns in its text.")

(defconst lucido-gap 2
  "How many columns are between a cell and the next.")

(defconst lucido-closed-mark " …"
  "What is seen after the head of a fold that is closed over something.
It is of how a lucido is seen: no line has it in its text.")

;;;; The nodes

(defun lucido-node-p (value)
  "Whether VALUE has the shape of a node: (TAG ATTRIBUTES . CHILDREN)."
  (and (consp value) (memq (car value) lucido-tags) (consp (cdr value)) (listp (cadr value)) t))

(defun lucido-attribute (node name)
  "The attribute NAME of NODE, or nil if it has none."
  (alist-get name (cadr node)))

(defun lucido-children (node)
  "The children of NODE: nodes and strings."
  (cddr node))

(defun lucido--inline-p (child)
  "Whether CHILD is part of a line: a text or a span."
  (or (stringp child) (eq (car child) 'span)))

(defun lucido--well-made-p (node)
  "Whether NODE holds what a node of its tag can, its children being well made.
A span, a line and a row hold texts and spans; a stack and a table the other
nodes; a fold a line or a row, its head, and then as a stack.  No two children
have the same id."
  (let* ((children (lucido-children node))
         (ids (seq-filter #'identity
                          (seq-map (lambda (child) (and (consp child) (lucido-attribute child 'id)))
                                   children))))
    (and (= (length ids) (length (seq-uniq ids)))
         (pcase (car node)
           ((or 'span 'line 'row) (seq-every-p #'lucido--inline-p children))
           ((or 'stack 'table) (not (seq-some #'lucido--inline-p children)))
           ('fold (and (consp (car children))
                       (memq (car (car children)) '(line row))
                       (not (seq-some #'lucido--inline-p children))))))))

(defun lucido-p (value)
  "Whether VALUE is a lucido: a node well made, all the way down."
  (and (lucido-node-p value)
       (seq-every-p (lambda (attribute) (memq (car-safe attribute) lucido-attributes)) (cadr value))
       (seq-every-p (lambda (column) (stringp (if (consp column) (car column) column)))
                    (lucido-attribute value 'columns))
       (seq-every-p (lambda (child)
                      (if (stringp child) (not (string-search "\n" child)) (lucido-p child)))
                    (lucido-children value))
       (lucido--well-made-p value)))

(defun lucido--flat (things)
  "THINGS as the children of a node: nodes and strings, in order.
A nil is no child, and a list or a vector of children is those children: who
maps over what it has needs no `apply'."
  (seq-mapcat (lambda (thing)
                (cond ((null thing) nil)
                      ((stringp thing)
                       (if (string-search "\n" thing)
                           (signal 'wrong-type-argument (list 'lucido-text thing))
                         (list thing)))
                      ((lucido-node-p thing) (list thing))
                      ((or (proper-list-p thing) (vectorp thing)) (lucido--flat thing))
                      (t (signal 'wrong-type-argument (list 'lucido-child thing)))))
              things))

(defun lucido--node (tag arguments)
  "The node TAG of ARGUMENTS: its attributes, then its children.
The attributes are keywords, each with its value.  What is not well made is
refused: (wrong-type-argument lucido NODE)."
  (named-let next ((arguments arguments) (attributes nil))
    (if (keywordp (car-safe arguments))
        (let ((name (intern (substring (symbol-name (car arguments)) 1))))
          (unless (memq name lucido-attributes)
            (signal 'wrong-type-argument (list 'lucido-attribute (car arguments))))
          (next (cddr arguments) (cons (cons name (cadr arguments)) attributes)))
      (let ((node (cons tag (cons (reverse attributes) (lucido--flat arguments)))))
        (if (lucido--well-made-p node)
            node
          (signal 'wrong-type-argument (list 'lucido node)))))))

(defun lucido-span (&rest arguments)
  "A stretch of a line: ARGUMENTS are its attributes, then texts and spans."
  (lucido--node 'span arguments))

(defun lucido-line (&rest arguments)
  "A line: ARGUMENTS are its attributes, then texts and spans."
  (lucido--node 'line arguments))

(defun lucido-row (&rest arguments)
  "A line of cells: ARGUMENTS are its attributes, then a text or a span a cell.
The cells are in the columns of the table the row is in."
  (lucido--node 'row arguments))

(defun lucido-stack (&rest arguments)
  "Nodes one under the other: ARGUMENTS are its attributes, then the nodes."
  (lucido--node 'stack arguments))

(defun lucido-fold (&rest arguments)
  "A head and what is under it: ARGUMENTS are its attributes, the head, the body.
The head is a line or a row.  The body is written when the fold is open."
  (lucido--node 'fold arguments))

(defun lucido-table (&rest arguments)
  "Nodes whose rows are in columns: ARGUMENTS are its attributes, then the nodes.
Its attribute `columns' names them: each is a name, or a name and how wide the
column is, in the words of `vtable': (NAME :width N), or :min-width, or
:max-width.  A column is as wide as its widest cell, within what it says."
  (lucido--node 'table arguments))

(defun lucido-on (key name message)
  "A handler: on KEY, which NAME says to a person, MESSAGE is sent.
KEY is as Emacs writes it, \"s\" or \"RET\".  It is (on KEY NAME MESSAGE), and
the attribute `on' of a node is one of them, or a list."
  (list 'on key name message))

(defun lucido-handlers (node)
  "The handlers of NODE, a list: what its attribute `on' says."
  (let ((on (and (consp node) (lucido-attribute node 'on))))
    (if (eq (car-safe on) 'on) (list on) on)))

;;;; The pieces made of nodes: functions, not nodes

(defun lucido-section (id title &rest body)
  "A fold known by ID, with the line TITLE as its head, a heading, over BODY."
  (lucido-fold :id id (lucido-line :class 'heading title) body))

(defun lucido-button (label name message)
  "A span one acts on: [LABEL], which on RET sends MESSAGE.
NAME says to a person what it does."
  (lucido-span :class 'button :on (lucido-on "RET" name message) "[" label "]"))

;;;; Where a node is

(defun lucido-step (node place)
  "What NODE, the child at PLACE of its parent, adds to a path.
Its id, or (nth PLACE) if it has none."
  (or (and (consp node) (lucido-attribute node 'id)) (list 'nth place)))

(defun lucido-ids (path)
  "The ids in PATH, the outermost first: what the node there is, and whose."
  (seq-remove (lambda (step) (eq (car-safe step) 'nth)) path))

(defun lucido-along (lucido path)
  "The nodes from CARTONE to the one at PATH, the outermost first.
It is nil if no node is at PATH."
  (named-let next ((node lucido) (path path) (along nil))
    (cond ((null path) (reverse (cons node along)))
          ((stringp node) nil)
          (t (let ((child (seq-some #'identity
                                    (seq-map-indexed
                                     (lambda (child place)
                                       (and (equal (lucido-step child place) (car path))
                                            (list child)))
                                     (lucido-children node)))))
               (and child (next (car child) (cdr path) (cons node along))))))))

(defun lucido-keys (lucido path)
  "The handlers that hold at PATH in CARTONE, the innermost first.
Those of the node there and of each node it is in.  Of two with the same key
the inner one holds, and the outer is not given."
  (seq-uniq (seq-mapcat #'lucido-handlers (reverse (lucido-along lucido path)))
            (lambda (one other) (equal (nth 1 one) (nth 1 other)))))

;;;; The text: what is written of a lucido

(defun lucido--plain (inline)
  "The text of INLINE, a text or a span."
  (if (stringp inline) inline (mapconcat #'lucido--plain (lucido-children inline) "")))

(defun lucido--each (function children)
  "The lists FUNCTION gives of each of CHILDREN and its place, one after the other."
  (seq-mapcat #'identity (seq-map-indexed function children)))

(defun lucido--rows (node depth)
  "The rows in NODE that are of the table NODE is in: (DEPTH . WIDTHS) each.
DEPTH is how many folds the row is under, NODE being under DEPTH; WIDTHS are
those of its cells.  A table inside is not looked into: its rows are its own."
  (pcase (car-safe node)
    ('row (list (cons depth (seq-map (lambda (cell) (string-width (lucido--plain cell)))
                                     (lucido-children node)))))
    ('stack (seq-mapcat (lambda (child) (lucido--rows child depth)) (lucido-children node)))
    ('fold (append (lucido--rows (car (lucido-children node)) depth)
                   (seq-mapcat (lambda (child) (lucido--rows child (1+ depth)))
                               (cdr (lucido-children node)))))))

(defun lucido--column (column)
  "COLUMN, as a table names it, as (NAME . SAYS): SAYS is a plist, of how wide."
  (if (consp column) column (list column)))

(defun lucido--widths (rows columns)
  "How wide each column is, for ROWS and what COLUMNS say.
As wide as its widest cell, or its name; no less than its :min-width, no more
than its :max-width; or its :width, whatever is in it."
  (let ((all (seq-map #'cdr rows)))
    (seq-map (lambda (place)
               (pcase-let* ((`(,name . ,says) (lucido--column (nth place columns)))
                            (widest (apply #'max (string-width (or name ""))
                                           (seq-filter #'identity
                                                       (seq-map (lambda (one) (nth place one)) all)))))
                 (or (plist-get says :width)
                     (min (max widest (or (plist-get says :min-width) 0))
                          (or (plist-get says :max-width) most-positive-fixnum)))))
             (number-sequence 0 (1- (apply #'max (length columns) (seq-map #'length all)))))))

(defun lucido--with-class (node classes)
  "CLASSES, the innermost first, with that of NODE before them if it has one."
  (let ((class (lucido-attribute node 'class)))
    (if class (cons class classes) classes)))

(defun lucido--pieces (inline path classes)
  "INLINE, at PATH, as pieces: (TEXT CLASSES PATH) each.
CLASSES are those of the nodes it is in, the innermost first."
  (if (stringp inline)
      (list (list inline classes path))
    (let ((classes (lucido--with-class inline classes)))
      (lucido--each (lambda (child place)
                      (lucido--pieces child (append path (list (lucido-step child place))) classes))
                    (lucido-children inline)))))

(defun lucido--width (pieces)
  "How many columns PIECES take."
  (apply #'+ (seq-map (lambda (piece) (string-width (car piece))) pieces)))

(defun lucido--cut (pieces width)
  "PIECES, in no more than WIDTH columns: what does not fit ends in an ellipsis."
  (if (<= (lucido--width pieces) width)
      pieces
    (pcase-let ((`(,kept ,_ ,at)
                 (seq-reduce (pcase-lambda (`(,kept ,room ,_) `(,text ,classes ,path))
                               (let ((fits (truncate-string-to-width text room)))
                                 (list (if (string-empty-p fits)
                                           kept
                                         (append kept (list (list fits classes path))))
                                       (- room (string-width fits))
                                       path)))
                             pieces (list nil (max 0 (1- width)) nil))))
      (and (> width 0) (append kept (list (list "…" '(cut) at)))))))

(defun lucido--in-columns (cells widths path)
  "CELLS, a list of pieces each, as the pieces of one row at PATH.
Each is cut to the width of its column, of WIDTHS; each but the last is filled
to it, and a gap is after it.  A cell with no column is as wide as it is."
  (lucido--each
   (lambda (cell place)
     (let* ((column (nth place widths))
            (cell (if column (lucido--cut cell column) cell))
            (width (lucido--width cell)))
       (if (= place (1- (length cells)))
           cell
         (append cell
                 (list (list (make-string (+ (max 0 (- (or column width) width)) lucido-gap) ?\s)
                             nil path))))))
   cells))

(defun lucido--names (table path depth classes)
  "The names of the columns of TABLE, at PATH, as a line; nil if it names none.
It is as deep as the first of its rows, or as DEPTH if it has none: the names
are where the rows are.  CLASSES are those of the nodes TABLE is in."
  (let ((columns (lucido-attribute table 'columns))
        (rows (seq-mapcat (lambda (child) (lucido--rows child depth)) (lucido-children table))))
    (and columns
         (list 'laid path (or (car (car rows)) depth)
               (lucido--in-columns
                (seq-map (lambda (column)
                           (list (list (car (lucido--column column))
                                       (cons 'header (lucido--with-class table classes)) path)))
                         columns)
                (lucido--widths rows columns) path)
               nil nil))))

(defun lucido--outer (classes node)
  "CLASSES without that of NODE, which is the first of them if NODE has one."
  (if (lucido-attribute node 'class) (cdr classes) classes))

(defun lucido--lines (node path context)
  "The lines of NODE, at PATH, in CONTEXT: (DEPTH WIDTHS CLASSES UNDER).
DEPTH is how many folds it is under, and UNDER says which; WIDTHS are those of
the columns of the table it is in, CLASSES those of the nodes it is in."
  (pcase-let* ((`(,depth ,widths ,classes ,under) context)
               (classes (lucido--with-class node classes))
               (children (lucido-children node))
               (inside (lambda (depth widths under)
                         (lambda (child place)
                           (lucido--lines child (append path (list (lucido-step child place)))
                                          (list depth widths classes under)))))
               (pieces (lambda (child place)
                         (lucido--pieces child (append path (list (lucido-step child place)))
                                         classes))))
    (pcase-exhaustive (car node)
      ('line (list (list 'laid path depth (lucido--each pieces children) under nil)))
      ('row (list (list 'laid path depth
                        (lucido--in-columns (seq-map-indexed pieces children) widths path)
                        under nil)))
      ('stack (lucido--each (funcall inside depth widths under) children))
      ('table
       (let* ((rows (seq-mapcat (lambda (child) (lucido--rows child depth)) children))
              (widths (lucido--widths rows (lucido-attribute node 'columns)))
              (names (lucido--names node path depth (lucido--outer classes node))))
         (append
          ;; The names of the table that is the whole page are not a line of the text: they
          ;; are shown above it, where Emacs shows them (`lucido-header').
          (and names path (pcase-let ((`(laid ,at ,deep ,what . ,_) names))
                            (list (list 'laid at deep what under nil))))
          (lucido--each (funcall inside depth widths under) children))))
      ('fold
       (let* ((says (assq 'open (cadr node)))
              (this (cons path (if says (and (cdr says) t) t)))
              (head (funcall (funcall inside depth widths under) (car children) 0))
              (body (lucido--each (lambda (child place)
                                    (funcall (funcall inside (1+ depth) widths
                                                      (append under (list this)))
                                             child (1+ place)))
                                  (cdr children))))
         (append (if body
                     (pcase-let ((`((laid ,at ,deep ,what ,above ,_)) head))
                       (list (list 'laid at deep what above this)))
                   head)
                 body))))))

(defun lucido--checked (lucido)
  "LUCIDO, if it is one that can be a page; or it is refused.
What is not a lucido, or is a span: (wrong-type-argument lucido IT)."
  (if (and (lucido-p lucido) (not (eq (car lucido) 'span)))
      lucido
    (signal 'wrong-type-argument (list 'lucido lucido))))

(defun lucido-render (lucido)
  "The lines written of LUCIDO, all of them: also those under a closed fold.
Each is (laid PATH DEPTH PIECES UNDER HEAD): the path of the node the line is
of; how many folds it is under; what is on it, (TEXT CLASSES PATH) each, a
text, the classes of the nodes it is in, the innermost first, and the path of
the innermost; the folds it is under, (PATH . OPEN) each, the outermost first,
OPEN being how the fold starts; and, if the line is the head of a fold that has
something under it, that fold, as (PATH . OPEN)."
  (lucido--lines (lucido--checked lucido) nil (list 0 nil nil nil)))

(defun lucido-header (lucido)
  "The names of the columns of LUCIDO, if it is a table that names them; or nil.
As a line, like those of `lucido-render'.  The names of the table that is the
whole page are shown above the text, as Emacs does, and are not in it; those of
a table inside are a line of the text."
  (let ((lucido (lucido--checked lucido)))
    (and (eq (car lucido) 'table)
         (lucido--names lucido nil 0 nil))))

(defun lucido-laid-path (laid)
  "The path of the node the line LAID is of."
  (nth 1 laid))

(defun lucido-laid-depth (laid)
  "How many folds the line LAID is under: how far in it is drawn."
  (nth 2 laid))

(defun lucido-laid-pieces (laid)
  "What is on the line LAID: (TEXT CLASSES PATH) each."
  (nth 3 laid))

(defun lucido-laid-text (laid)
  "The text of the line LAID."
  (mapconcat #'car (lucido-laid-pieces laid) ""))

(defun lucido-text (lucido)
  "The text written of LUCIDO: each of its lines, and a newline after each."
  (mapconcat (lambda (laid) (concat (lucido-laid-text laid) "\n")) (lucido-render lucido) ""))

;;;; How one is looking: the folds a person opened and closed

(defun lucido--open-p (fold looking)
  "Whether FOLD, (PATH . OPEN), is open when one is looking as LOOKING says."
  (and (cdr (or (assoc (car fold) looking) fold)) t))

(defun lucido-open-p (fold path looking)
  "Whether the node FOLD, at PATH, is open when one is looking as LOOKING says.
LOOKING is an alist from paths to whether the fold there is open: what a person
chose.  If it says nothing of PATH, the fold is as its attribute `open' says,
and open if it has none."
  (let ((says (assq 'open (cadr fold))))
    (lucido--open-p (cons path (if says (cdr says) t)) looking)))

(defun lucido-toggled (lucido path looking)
  "LOOKING after one opened, or closed, the fold at PATH in LUCIDO.
If no fold is at PATH it is LOOKING."
  (let ((fold (car (last (lucido-along lucido path)))))
    (if (eq (car-safe fold) 'fold)
        (cons (cons path (not (lucido-open-p fold path looking)))
              (seq-remove (lambda (choice) (equal (car choice) path)) looking))
      looking)))

(defun lucido-shown-p (laid looking)
  "Whether the line LAID is seen when one is looking as LOOKING says.
It is, if every fold it is under is open."
  (seq-every-p (lambda (fold) (lucido--open-p fold looking)) (nth 4 laid)))

(defun lucido-closed-p (laid looking)
  "Whether the line LAID is the head of a fold that is closed over something.
When one is looking as LOOKING says."
  (and (nth 5 laid) (not (lucido--open-p (nth 5 laid) looking))))

(defun lucido-seen (lucido &optional looking)
  "What one sees of LUCIDO when one is looking as LOOKING says: a string.
The names of its columns, if it is a table that names them; then the lines that
are shown, each drawn as far in as it is deep, and with a mark after it if it
is the head of a fold closed over something.  It is what Emacs draws of the
text, said here for who has no window: a test, a book."
  (mapconcat (lambda (laid)
               (concat (make-string (* (lucido-laid-depth laid) lucido-indent) ?\s)
                       (lucido-laid-text laid)
                       (if (lucido-closed-p laid looking) lucido-closed-mark "")))
             (append (and (lucido-header lucido) (list (lucido-header lucido)))
                     (seq-filter (lambda (laid) (lucido-shown-p laid looking))
                                 (lucido-render lucido)))
             "\n"))

(provide 'lucido)
;;; lucido.el ends here
