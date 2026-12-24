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
(require 'lucido-pages (expand-file-name "lucido-pages.el" (file-name-directory (or load-file-name ""))))

;;;; A page: the list of Ponteggio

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

;;;; Where one rests, when the line one was on is gone

(defun lucido-test--rests (olds news place)
  "The text of the line of NEWS one rests on, having been on PLACE of OLDS."
  (let ((rest (lucido-rest olds news place)))
    (and rest (string-trim (lucido-laid-text (nth rest news))))))

(ert-deftest lucido-rest-stays-in-its-fold ()
  "One whose line is gone is on what is left nearest to it, in the fold it was in."
  (let* ((all (lucido-render (lucido-test--list lucido-test--sections)))
         (on (lambda (text) (seq-position all text (lambda (laid text)
                                                     (string-search text (lucido-laid-text laid))))))
         (without (lambda (spaces rows details)
                    (lucido-render (lucido-test--list
                                    (lucido-test--some lucido-test--sections spaces rows details))))))
    ;; The line is still there: one is on it.
    (should (equal (lucido-test--rests all all (funcall on "make lint")) "make lint"))
    ;; A detail goes and its agent stays: on the agent, not on what comes after.
    (should (string-prefix-p "claude<2>"
                             (lucido-test--rests all (funcall without nil nil '(nil)) (funcall on "make lint"))))
    ;; The last agent of a space goes: on the line before it, in its space.  It is the last
    ;; of the detail of the agent before: if that is closed, who shows it is on its head.
    (should (string-prefix-p "fa "
                             (lucido-test--rests all (funcall without nil '(t nil) nil) (funcall on "claude<2>"))))
    ;; The first goes: on the one after it.
    (should (string-prefix-p "claude<2>"
                             (lucido-test--rests all (funcall without nil '(nil t) nil) (funcall on "b  "))))
    ;; All the agents of a space go: on its title.
    (should (string-prefix-p "api  /work/api/"
                             (lucido-test--rests all (funcall without nil '(nil nil t) nil)
                                                 (funcall on "claude<2>"))))
    ;; The space goes: on what is left, the space after it.
    (should (string-prefix-p "web  /work/web/"
                             (lucido-test--rests all (funcall without '(nil t) nil nil) (funcall on "make lint"))))
    ;; Nothing is left.
    (should (equal (lucido-rest all nil (funcall on "make lint")) nil))))

;;;; A page: a status, sections in sections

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

(defun lucido-test--starts (laid)
  "The columns where the cells of the row LAID begin, counted from the first.
What is of the row itself is what fills; what is of a node in it is a cell."
  (let ((starts (car (seq-reduce
                      (pcase-lambda (`(,starts ,column ,in-cell) `(,text ,_ ,path ,_))
                        (let ((cell (not (equal path (lucido-laid-path laid)))))
                          (list (if (and cell (not in-cell)) (append starts (list column)) starts)
                                (+ column (string-width text))
                                cell)))
                      (lucido-laid-pieces laid) (list nil 0 nil)))))
    (seq-map (lambda (start) (- start (car starts))) starts)))

(defun lucido-test--table-of (lucido path)
  "The path of the table the node at PATH of LUCIDO is in: a list of it, or nil."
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
    "Each line written, and each piece of it, is of a node of the lucido, and has its keys; a line is one line."
    (list (lucido-test--gen 2))
    (lambda (lucido)
      (seq-every-p
       (lambda (laid)
         (and (lucido-along lucido (lucido-laid-path laid))
              (not (string-search "\n" (lucido-laid-text laid)))
              (seq-every-p (pcase-lambda (`(,_ ,_ ,path ,keys))
                             (and (lucido-along lucido path)
                                  (lucido-test--under-p path (lucido-laid-path laid))
                                  ;; And the keys it has are those that hold at its path.
                                  (equal keys (lucido-keys lucido path))))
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
    'lucido-rest-is-on-what-is-left
    "One rests on one's line if it is still there; otherwise on a line that is; on none only if none is."
    (list (sinopia-gen-list (sinopia-gen-element '(t nil)))
          (sinopia-gen-list (sinopia-gen-element '(t nil)))
          (sinopia-gen-list (sinopia-gen-element '(t nil)))
          (sinopia-gen-nat))
    (lambda (spaces rows details n)
      (let* ((olds (lucido-render (lucido-test--list lucido-test--sections)))
             (news (lucido-render (lucido-test--list
                                   (lucido-test--some lucido-test--sections spaces rows details))))
             (place (% n (length olds)))
             (paths (seq-map #'lucido-laid-path news))
             (rest (lucido-rest olds news place)))
        (cond ((member (lucido-laid-path (nth place olds)) paths)
               (equal (lucido-laid-path (nth rest news)) (lucido-laid-path (nth place olds))))
              ((null news) (null rest))
              (t (and rest (nth rest news) t))))))
   (sinopia-law
    'lucido-rest-is-by-the-id-whatever-it-is-of
    "One is on the line of the same id also if it was a line and is a fold now, or the other way."
    (list (sinopia-gen-list (sinopia-gen-tuple (list (sinopia-gen-element '(t nil))
                                                     (sinopia-gen-element '(t nil)))))
          (sinopia-gen-nat))
    (lambda (folds n)
      (or (null folds)
          (let* ((page (lambda (fold-p)
                         (lucido-render
                          (lucido-stack
                           (seq-map-indexed
                            (lambda (one id)
                              (if (funcall fold-p one)
                                  (lucido-fold :id id (lucido-line "what") (lucido-line "under"))
                                (lucido-line :id id "what")))
                            folds)))))
                 (olds (funcall page #'car))
                 (news (funcall page #'cadr))
                 (id (% n (length folds)))
                 (place (seq-position olds (list id)
                                      (lambda (laid ids) (equal (lucido-ids (lucido-laid-path laid)) ids))))
                 (rest (nth (lucido-rest olds news place) news)))
            (and (equal (lucido-ids (lucido-laid-path rest)) (list id))
                 (equal (lucido-laid-text rest) "what"))))))
   (sinopia-law
    'lucido-columns-are-seen-in-line
    "The cells of a column are seen one under the other, however many folds each row is under, and its name."
    (list (sinopia-gen-list (sinopia-gen-tuple (list (sinopia-gen-element '(0 0 1 2))
                                                     (sinopia-gen-string "ab漢")))))
    (lambda (rows)
      (let ((seen (lucido-seen
                   (lucido-table
                    :columns '("name" "@")
                    (seq-map (pcase-lambda (`(,deep ,text))
                               (named-let within ((deep deep) (row (lucido-row text "@")))
                                 (if (= deep 0) row
                                   (within (1- deep) (lucido-fold (lucido-line "head") row)))))
                             rows)))))
        (= 1 (length (seq-uniq (seq-map (lambda (line) (string-width (car (split-string line "@"))))
                                        (seq-filter (lambda (line) (string-search "@" line))
                                                    (split-string seen "\n")))))))))
   (sinopia-law
    'lucido-a-choice-lasts-as-long-as-its-fold
    "What a person chose for a fold is kept while the fold is there, also with nothing under it, and no longer."
    (list (lucido-test--gen-list) (lucido-test--gen-list) (sinopia-gen-nat) (sinopia-gen-element '(t nil)))
    (lambda (one other n open)
      (let ((folds (lucido-test--folds one nil)))
        (or (null folds)
            (let* ((path (nth (% n (length folds)) folds))
                   (choice (list (cons path open))))
              (equal (lucido-kept (lucido-render other) choice)
                     (and (member path (lucido-test--folds other nil)) choice)))))))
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
