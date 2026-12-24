;;; lucido-pages.el --- Pages written in Lucido, and generators of lucidi, for the tests  -*- lexical-binding: t; -*-

;;; Commentary:
;; What the tests of Lucido have in common: four pages written for true (a list of agents by
;; the space they work in, a status with sections in sections, a form with buttons, a long
;; log), and the generators the laws are tried on.  It has no test: it is required.

;;; Code:

(require 'seq)
(require 'subr-x)
(require 'sinopia-law)
(require 'lucido)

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

(defun lucido-test--some (sections spaces rows details)
  "SECTIONS with only what the masks SPACES, ROWS and DETAILS keep: lists of t and nil.
Each is asked by place, round and round: a space, a row of any space, its detail."
  (let ((kept (lambda (mask place) (or (null mask) (nth (% place (length mask)) mask)))))
    (seq-filter
     #'identity
     (seq-map-indexed
      (lambda (section place)
        (and (funcall kept spaces place)
             (seq-let (space title garzoni) section
               (list space title
                     (seq-filter
                      #'identity
                      (seq-map-indexed
                       (lambda (row at)
                         (and (funcall kept rows (+ place at))
                              (seq-let (id cells detail) row
                                (list id cells (and (funcall kept details (+ place at)) detail)))))
                       garzoni))))))
      sections))))

(defun lucido-test--gen-list ()
  "A generator of lists of Ponteggio, each with something of the whole one gone."
  (let ((mask (sinopia-gen-list (sinopia-gen-element '(t t t nil)))))
    (sinopia-gen-map (lambda (masks)
                       (lucido-test--list (apply #'lucido-test--some lucido-test--sections masks)))
                     (sinopia-gen-tuple (list mask mask mask)))))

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

(defun lucido-test--log (count)
  "A log of COUNT answers, the oldest first: who answered, and under it what."
  (lucido-stack
   (seq-map (lambda (n)
              (lucido-fold :id n
                            (lucido-line (format "%04d  garzone-%d" n (% n 3)))
                            (lucido-line (format "risposta %d" n))))
            (number-sequence 1 count))))

(defun lucido-test--gen-on ()
  "A generator of what the attribute `on' of a node is: nothing, a handler, two."
  (sinopia-gen-element (list nil nil
                             (lucido-on "k" "inner" 1)
                             (list (lucido-on "k" "outer" 2) (lucido-on "s" "say" 3)))))

(defun lucido-test--gen-inline ()
  "A generator of what is on a line: a text, or a span of texts."
  (sinopia-gen-one-of
   (list (sinopia-gen-string "ab è")
         (sinopia-gen-map (pcase-lambda (`(,on ,text ,texts))
                            (lucido-span :class 'good :on on text texts))
                          (sinopia-gen-tuple (list (lucido-test--gen-on)
                                                   (sinopia-gen-string "ab")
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
             (sinopia-gen-map (pcase-lambda (`(,open ,on ,head ,body))
                                (lucido-fold :open open :on on head body))
                              (sinopia-gen-tuple (list (sinopia-gen-element '(t nil))
                                                       (lucido-test--gen-on)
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

(provide 'lucido-pages)
;;; lucido-pages.el ends here
