;;; lucido-test.el --- The laws of Lucido, and four pages written in it  -*- lexical-binding: t; -*-

;;; Commentary:
;; Run with:
;;
;;   emacs --batch -Q -L lisp -L ../sinopia/lisp -l test/lucido-test.el \
;;     -f ert-run-tests-batch-and-exit
;;
;; The pages are the proof on paper, written for true: a list of agents by the space they work
;; in, a status with sections in sections, a form with buttons, a long log.  Each says what a
;; view is in Lucido, and the text that is written of it.

;;; Code:

(require 'ert)
(require 'seq)
(require 'subr-x)
(require 'sinopia-law)
(require 'lucido)

;;;; A page: the list of Ponteggio

(defconst lucido-test--sections
  '(("/work/api/" "api  /work/api/  ! 1"
     (("1" ["b" "claude" "terminale" "" "* lavora" "2 aiutanti · Edit: src/a.el"]
       (("detto" "fix it" "and test it") ("fa" "Edit: src/a.el")))
      ("2" ["claude<2>" "claude" "testo" "" "! aspetta" "Bash: make test"]
       (("chiede" "Bash: make test" "make lint")))))
    ("/work/web/" "web  /work/web/"
     (("3" ["qwen" "qwen" "testo" "worktree" "~ uscito" "Fixed."] nil))))
  "What Ponteggio has of its agents: (SPACE TITLE ROWS), a row (ID CELLS DETAIL).")

(defun lucido-test--detail (detail)
  "The rows of DETAIL, (LABEL . LINES): the label is on the first."
  (seq-map-indexed (lambda (text place) (lucido-row (if (= place 0) (car detail) "") text))
                   (cdr detail)))

(defun lucido-test--garzone (row)
  "The fold of ROW, (ID CELLS DETAIL): its cells, and under them its detail."
  (seq-let (id cells detail) row
    (lucido-fold :id id :open nil
                  :on (list (lucido-on "RET" "vai" (list 'go id))
                            (lucido-on "k" "chiudi" (list 'close id)))
                  (lucido-row cells)
                  (and detail (lucido-table (seq-map #'lucido-test--detail detail))))))

(defun lucido-test--section (section)
  "The fold of SECTION, (SPACE TITLE ROWS): its title, and under it its agents."
  (seq-let (space title rows) section
    (lucido-fold :id space
                  :on (lucido-on "RET" "apri la cartella" (list 'directory space))
                  (lucido-line :class 'heading title)
                  (seq-map #'lucido-test--garzone rows))))

(defun lucido-test--list (sections)
  "The list of Ponteggio, of SECTIONS: this is all of its view."
  (lucido-table :columns '("Garzone" "Agente" "Canale" "Dove" "Stato" "In breve")
                 (seq-map #'lucido-test--section sections)))

(ert-deftest lucido-page-list ()
  "The list: sections, rows in columns across them, a detail in columns of its own."
  (let ((list (lucido-test--list lucido-test--sections)))
    (should (lucido-p list))
    (should (equal (lucido-seen list)
                   (string-join
                  '("  Garzone    Agente  Canale     Dove      Stato      In breve"
                    "api  /work/api/  ! 1"
                    "  b          claude  terminale            * lavora   2 aiutanti · Edit: src/a.el …"
                    "  claude<2>  claude  testo                ! aspetta  Bash: make test …"
                    "web  /work/web/"
                    "  qwen       qwen    testo      worktree  ~ uscito   Fixed.")
                  "\n")))
    ;; One opened the detail of an agent, and closed a space.
    (should (equal (lucido-seen list '((("/work/api/" "2") . t) (("/work/web/") . nil)))
                   (string-join
                  '("  Garzone    Agente  Canale     Dove      Stato      In breve"
                    "api  /work/api/  ! 1"
                    "  b          claude  terminale            * lavora   2 aiutanti · Edit: src/a.el …"
                    "  claude<2>  claude  testo                ! aspetta  Bash: make test"
                    "    chiede  Bash: make test"
                    "            make lint"
                    "web  /work/web/ …")
                  "\n")))))

(ert-deftest lucido-page-list-text-has-it-all ()
  "The text has what is closed too, no column for being deep, no mark, no names."
  (let ((text (lucido-text (lucido-test--list lucido-test--sections))))
    (should (string-prefix-p "api  /work/api/  ! 1\nb          claude  terminale" text))
    (should (string-search "\nchiede  Bash: make test\n        make lint\n" text))
    (should (string-suffix-p "~ uscito   Fixed.\n" text))
    (should-not (string-search "…" text))
    (should-not (string-search "Garzone" text))))

(ert-deftest lucido-columns-say-how-wide ()
  "A column is as wide as its widest cell, within what it says: a cell that is wider is cut."
  (should (equal (lucido-seen (lucido-table :columns '(("Nome" :max-width 6) ("Stato" :min-width 8) "Nota")
                                            (lucido-row "descrizione" "ok" "x")
                                            (lucido-row "api" "aspetta" "y")))
                 (string-join
                  '("Nome    Stato     Nota"
                    "descr…  ok        x"
                    "api     aspetta   y")
                  "\n")))
  (should (equal (lucido-seen (lucido-table :columns '(("a" :width 4) "b")
                                            (lucido-row "a" "b")
                                            (lucido-row "lunghissimo" "c")))
                 (string-join
                  '("a     b"
                    "a     b"
                    "lun…  c")
                  "\n")))
  ;; The names of a table that is not the whole page are a line of the text.
  (should (equal (lucido-text (lucido-stack (lucido-table :columns '("a" "b") (lucido-row "1" "2"))))
                 "a  b\n1  2\n"))
  (should-error (lucido-render (list 'table '((columns 7)))) :type 'wrong-type-argument))

(ert-deftest lucido-page-list-knows-what-the-text-does-not ()
  "On a line of a detail one is on its agent, in its space, and its keys hold."
  (let* ((list (lucido-test--list lucido-test--sections))
         (laid (seq-find (lambda (laid) (string-search "make lint" (lucido-laid-text laid)))
                         (lucido-render list)))
         (path (lucido-laid-path laid)))
    (should (equal (lucido-ids path) '("/work/api/" "2")))
    ;; RET is of the agent, not of the space: the inner one holds.
    (should (equal (lucido-keys list path)
                   '((on "RET" "vai" (go "2")) (on "k" "chiudi" (close "2")))))
    (should (equal (lucido-keys list '("/work/api/" (nth 0)))
                   '((on "RET" "apri la cartella" (directory "/work/api/")))))
    ;; TAB there closes the detail: the fold one is in is the agent's.
    (should (equal (lucido-toggled list '("/work/api/" "2") '((("/work/api/" "2") . t)))
                   '((("/work/api/" "2") . nil))))
    (should (equal (lucido-toggled list '("/work/api/" "2") nil)
                   '((("/work/api/" "2") . t))))
    (should (equal (lucido-toggled list path nil) nil))))

;;;; A page: a status, sections in sections

(defun lucido-test--status ()
  "A status as Magit shows one: what changed, file by file, and the last commits."
  (lucido-stack
   (lucido-line "Head:   " (lucido-span :class 'branch "main") "  la pagina è un albero")
   (lucido-line)
   (lucido-section
    'unstaged "Unstaged changes (2)"
    (lucido-fold :id "lisp/lucido.el"
                  :on (lucido-on "s" "stage" '(stage "lisp/lucido.el"))
                  (lucido-line "modified   lisp/lucido.el")
                  (lucido-fold :id 1
                                (lucido-line :class 'hunk "@@ -1,3 +1,4 @@")
                                (lucido-line :class 'context " (require 'seq)")
                                (lucido-line :class 'added "+(require 'subr-x)")))
    (lucido-fold :id "README.md" :open nil
                  :on (lucido-on "s" "stage" '(stage "README.md"))
                  (lucido-line "modified   README.md")
                  (lucido-line :class 'hunk "@@ -1 +1 @@")))
   (lucido-line)
   (lucido-section
    'recent "Recent commits"
    (lucido-table
     (lucido-row (lucido-span :class 'hash "3089178") "Merge pull request #6")
     (lucido-row (lucido-span :class 'hash "dfd6725") "Merge pull request #5")))))

(ert-deftest lucido-page-status ()
  "The status: a fold in a fold in a fold, and each line with what it means."
  (let ((status (lucido-test--status)))
    (should (equal (lucido-seen status)
                   (string-join
                    '("Head:   main  la pagina è un albero"
                      ""
                      "Unstaged changes (2)"
                      "  modified   lisp/lucido.el"
                      "    @@ -1,3 +1,4 @@"
                      "       (require 'seq)"
                      "      +(require 'subr-x)"
                      "  modified   README.md …"
                      ""
                      "Recent commits"
                      "  3089178  Merge pull request #6"
                      "  dfd6725  Merge pull request #5")
                    "\n")))
    ;; On a line of a hunk: which file, which hunk; s stages the file; what the line means.
    (let ((laid (seq-find (lambda (laid) (string-search "subr-x" (lucido-laid-text laid)))
                          (lucido-render status))))
      (should (equal (lucido-ids (lucido-laid-path laid)) '(unstaged "lisp/lucido.el" 1)))
      (should (equal (lucido-keys status (lucido-laid-path laid))
                     '((on "s" "stage" (stage "lisp/lucido.el")))))
      (should (equal (nth 1 (car (last (lucido-laid-pieces laid)))) '(added))))))

;;;; A page: a form with buttons

(defun lucido-test--form ()
  "A form: what one is about to open, a button to change each thing, and to go on."
  (lucido-stack
   (lucido-line :class 'heading "Nuovo garzone")
   (lucido-table
    (lucido-row "Agente" "claude" (lucido-button "cambia" "cambia agente" '(ask agent)))
    (lucido-row "Cartella" "~/src/api/" (lucido-button "cambia" "cambia cartella" '(ask folder)))
    (lucido-row "Worktree" "no" (lucido-button "sì" "su un worktree" '(worktree t))))
   (lucido-line)
   (lucido-line (lucido-button "Apri" "apri il garzone" '(open))
                 "  "
                 (lucido-button "Annulla" "lascia" '(leave)))))

(ert-deftest lucido-page-form ()
  "The form: a button is a stretch of a line, and RET holds on it, not beside it."
  (let* ((form (lucido-test--form))
         (laid (car (last (lucido-render form))))
         (on (lambda (text)
               (nth 2 (seq-find (lambda (piece) (equal (car piece) text)) (lucido-laid-pieces laid))))))
    (should (equal (lucido-seen form)
                   (string-join
                  '("Nuovo garzone"
                    "Agente    claude      [cambia]"
                    "Cartella  ~/src/api/  [cambia]"
                    "Worktree  no          [sì]"
                    ""
                    "[Apri]  [Annulla]")
                  "\n")))
    (should (equal (lucido-keys form (funcall on "Apri")) '((on "RET" "apri il garzone" (open)))))
    (should (equal (lucido-keys form (funcall on "Annulla")) '((on "RET" "lascia" (leave)))))
    (should (equal (lucido-keys form (funcall on "  ")) nil))
    (should (equal (nth 1 (seq-find (lambda (piece) (equal (car piece) "Apri"))
                                    (lucido-laid-pieces laid)))
                   '(button)))))

;;;; A page: a long log

(defun lucido-test--log (count)
  "A log of COUNT answers, the oldest first: who answered, and under it what."
  (lucido-stack
   (seq-map (lambda (n)
              (lucido-fold :id n
                            (lucido-line (format "%04d  garzone-%d" n (% n 3)))
                            (lucido-line (format "risposta %d" n))))
            (number-sequence 1 count))))

(ert-deftest lucido-page-log ()
  "The log: a stack of what has an id, as long as one likes."
  (should (equal (lucido-seen (lucido-test--log 2) '(((2) . nil)))
                 "0001  garzone-1\n  risposta 1\n0002  garzone-2 …"))
  (let ((laid (lucido-render (lucido-test--log 3000))))
    (should (equal (length laid) 6000))
    (should (string-suffix-p "risposta 3000\n" (lucido-text (lucido-test--log 3000))))
    (should (equal (lucido-ids (lucido-laid-path (car (last laid)))) '(3000)))))

;;;; What is not a lucido

(ert-deftest lucido-refuses-what-is-not-well-made ()
  "A node holds what its tag can: the rest is refused when it is made."
  (should-error (lucido-line "one\ntwo") :type 'wrong-type-argument)
  (should-error (lucido-line (lucido-line "a")) :type 'wrong-type-argument)
  (should-error (lucido-stack "a") :type 'wrong-type-argument)
  (should-error (lucido-fold) :type 'wrong-type-argument)
  (should-error (lucido-fold (lucido-stack)) :type 'wrong-type-argument)
  (should-error (lucido-stack (lucido-line :id 1) (lucido-line :id 1)) :type 'wrong-type-argument)
  (should-error (lucido-line :colour 'red "a") :type 'wrong-type-argument)
  (should-error (lucido-line 7) :type 'wrong-type-argument)
  (should-error (lucido-render (lucido-span "a")) :type 'wrong-type-argument)
  (should-error (lucido-render '(stack nil "a")) :type 'wrong-type-argument)
  ;; A nil is no child, and a list of children is those children.
  (should (equal (lucido-stack nil (list (lucido-line "a") (list (lucido-line "b"))) nil)
                 '(stack nil (line nil "a") (line nil "b"))))
  (should (equal (lucido-row ["a" "b"]) '(row nil "a" "b")))
  (should (equal (lucido-line :id 'x :class 'heading "a") '(line ((id . x) (class . heading)) "a"))))

;;;; The laws

(defun lucido-test--gen-inline ()
  "A generator of what is on a line: a text, or a span of texts."
  (sinopia-gen-one-of
   (list (sinopia-gen-string "ab è")
         (sinopia-gen-map (pcase-lambda (`(,text ,texts)) (lucido-span :class 'good text texts))
                          (sinopia-gen-tuple (list (sinopia-gen-string "ab")
                                                   (sinopia-gen-list (sinopia-gen-string "ab"))))))))

(defun lucido-test--gen-leaf ()
  "A generator of a line, or of a row."
  (sinopia-gen-one-of
   (list (sinopia-gen-map #'lucido-line (sinopia-gen-list (lucido-test--gen-inline)))
         (sinopia-gen-map #'lucido-row (sinopia-gen-list (lucido-test--gen-inline))))))

(defun lucido-test--gen (depth)
  "A generator of lucidi at most DEPTH deep: stacks, tables and folds of them."
  (if (= depth 0)
      (lucido-test--gen-leaf)
    (let ((children (sinopia-gen-list (lucido-test--gen (1- depth)))))
      (sinopia-gen-one-of
       (list (lucido-test--gen-leaf)
             (sinopia-gen-map #'lucido-stack children)
             (sinopia-gen-map (lambda (children) (lucido-table :columns '("a" "bb") children)) children)
             (sinopia-gen-map #'lucido-table children)
             (sinopia-gen-map (pcase-lambda (`(,open ,head ,body)) (lucido-fold :open open head body))
                              (sinopia-gen-tuple (list (sinopia-gen-element '(t nil))
                                                       (lucido-test--gen-leaf)
                                                       children))))))))

(defun lucido-test--folds (node path)
  "The paths of the folds in NODE, which is at PATH."
  (and (consp node)
       (append (and (eq (car node) 'fold) (list path))
               (seq-mapcat #'identity
                           (seq-map-indexed
                            (lambda (child place)
                              (lucido-test--folds child (append path (list (lucido-step child place)))))
                            (lucido-children node))))))

(defun lucido-test--under-p (path above)
  "Whether PATH is ABOVE or under it."
  (equal (seq-take path (length above)) above))

(defun lucido-test--starts (laid)
  "The columns where the cells of the row LAID begin, counted from the first.
What is of the row itself is what fills; what is of a node in it is a cell."
  (let ((starts (car (seq-reduce
                      (pcase-lambda (`(,starts ,column ,in-cell) `(,text ,_ ,path))
                        (let ((cell (not (equal path (lucido-laid-path laid)))))
                          (list (if (and cell (not in-cell)) (append starts (list column)) starts)
                                (+ column (string-width text))
                                cell)))
                      (lucido-laid-pieces laid) (list nil 0 nil)))))
    (seq-map (lambda (start) (- start (car starts))) starts)))

(defun lucido-test--table-of (lucido path)
  "The path of the table the node at PATH of CARTONE is in: a list of it, or nil."
  (let* ((along (lucido-along lucido path))
         (place (seq-position (reverse (butlast along)) 'table
                              (lambda (node tag) (eq (car-safe node) tag)))))
    (and place (list (seq-take path (- (length along) 2 place))))))

(defconst lucido-test-laws
  (list
   (sinopia-law
    'lucido-closing-hides-the-body-and-no-more
    "With a fold closed, the lines that are not seen are those of its body: its head is, and all the rest."
    (list (lucido-test--gen 2) (sinopia-gen-nat))
    (lambda (lucido n)
      (let ((folds (lucido-test--folds lucido nil)))
        (or (null folds)
            (let* ((open (seq-map (lambda (path) (cons path t)) folds))
                   (path (nth (% n (length folds)) folds))
                   (fold (car (last (lucido-along lucido path))))
                   (head (append path (list (lucido-step (car (lucido-children fold)) 0)))))
              (seq-every-p
               (lambda (laid)
                 (let ((at (lucido-laid-path laid)))
                   (and (lucido-shown-p laid open)
                        (equal (lucido-shown-p laid (cons (cons path nil) open))
                               (or (lucido-test--under-p at head)
                                   (not (lucido-test--under-p at path))))
                        ;; The head says it is closed, if something is under it.
                        (equal (lucido-closed-p laid (cons (cons path nil) open))
                               (and (equal at head)
                                    (seq-some (lambda (other)
                                                (not (lucido-shown-p other (cons (cons path nil) open))))
                                              (lucido-render lucido))
                                    t)))))
               (lucido-render lucido)))))))
   (sinopia-law
    'lucido-every-line-is-of-a-node
    "Each line written, and each piece of it, is of a node of the lucido; a line is one line."
    (list (lucido-test--gen 2))
    (lambda (lucido)
      (seq-every-p
       (lambda (laid)
         (and (lucido-along lucido (lucido-laid-path laid))
              (not (string-search "\n" (lucido-laid-text laid)))
              (seq-every-p (pcase-lambda (`(,_ ,_ ,path))
                             (and (lucido-along lucido path)
                                  (lucido-test--under-p path (lucido-laid-path laid))))
                           (lucido-laid-pieces laid))))
       (lucido-render lucido))))
   (sinopia-law
    'lucido-rows-are-in-columns
    "Two rows of one table have their cells at the same columns, as many as both have."
    (list (lucido-test--gen 2))
    (lambda (lucido)
      (let* ((rows (seq-filter
                    (lambda (laid)
                      (eq (car-safe (car (last (lucido-along lucido (lucido-laid-path laid))))) 'row))
                    (lucido-render lucido)))
             (tabled (seq-filter #'car
                                 (seq-map (lambda (laid)
                                            (cons (lucido-test--table-of lucido (lucido-laid-path laid))
                                                  (lucido-test--starts laid)))
                                          rows))))
        (seq-every-p
         (lambda (one)
           (seq-every-p (lambda (other)
                          (or (not (equal (car one) (car other)))
                              (let ((both (min (length (cdr one)) (length (cdr other)))))
                                (equal (seq-take (cdr one) both) (seq-take (cdr other) both)))))
                        tabled))
         tabled))))
   (sinopia-law
    'lucido-looking-at-nothing-changes-nothing
    "What a person chose for a fold that is not there changes no line."
    (list (lucido-test--gen 2) (sinopia-gen-element '(t nil)))
    (lambda (lucido open)
      (equal (lucido-seen lucido (list (cons '(no such fold) open)))
             (lucido-seen lucido)))))
  "The laws of Lucido.")

(seq-do #'sinopia-law-ert lucido-test-laws)

(ert-deftest lucido-laws-see-what-counts ()
  "Among the lucidi the laws are tried on: a fold in a table, and tables with two rows."
  (let* ((lucidi (seq-map (lambda (seed) (sinopia-gen-run (lucido-test--gen 2) seed 8))
                           (number-sequence 1 200)))
         (count (lambda (holds) (seq-count holds lucidi)))
         (rows (lambda (lucido)
                 (seq-count (lambda (laid)
                              (lucido-test--table-of lucido (lucido-laid-path laid)))
                            (lucido-render lucido)))))
    (should (> (funcall count (lambda (lucido) (lucido-test--folds lucido nil))) 20))
    (should (> (funcall count (lambda (lucido)
                                (seq-some (lambda (path) (lucido-test--table-of lucido path))
                                          (lucido-test--folds lucido nil))))
               5))
    (should (> (funcall count (lambda (lucido) (> (funcall rows lucido) 2))) 10))))

(provide 'lucido-test)
;;; lucido-test.el ends here
