;;; libro.el --- The examples of the book, evaluated  -*- lexical-binding: t; -*-

;;; Commentary:
;; The book (libro/*.org) shows examples with what Emacs answered under them, in the #+RESULTS:
;; that Org writes.  The answers are not typed by hand: this file evaluates every block again,
;; with Spolvero loaded, and either writes the answers back (make libro) or checks that they
;; are still the ones written (the test `spolvero-libro-is-current').  So the text cannot drift
;; away from the code.  The tool is Sinopia's (github.com/avit-io/sinopia), which has it from
;; Intonaco.
;;
;;   emacs --batch -Q -L lisp -L ../sinopia/lisp -l tools/libro.el -f spolvero-libro-update

;;; Code:

(require 'org)
(require 'ob-emacs-lisp)
(require 'seq)
(require 'subr-x)                       ; named-let
(require 'sinopia)
(require 'spolvero)

(defconst spolvero-libro-dir
  (expand-file-name "../libro/" (file-name-directory (or load-file-name buffer-file-name)))
  "The directory of the book.")

(defun spolvero-libro-files ()
  "The chapters of the book, in order."
  (directory-files spolvero-libro-dir t "\\.org\\'"))

(defun spolvero-libro--evaluated (file)
  "The text of FILE with every block evaluated again, as a string."
  (with-temp-buffer
    (insert-file-contents file)
    ;; As if visiting the file, as the reader does: the same name, and libro/ as the directory.
    (rename-buffer (file-name-nondirectory file) t)
    (setq buffer-file-name file
          default-directory (file-name-directory file))
    ;; Docstrings quote as written, whatever the locale: curved quotes come and go with it.
    (let ((org-confirm-babel-evaluate nil)
          (text-quoting-style 'grave)
          ;; What an application says is said in the echo area: not among the answers.
          (inhibit-message t))
      (delay-mode-hooks (org-mode))
      (condition-case err
          (org-babel-execute-buffer)
        (error (error "%s, line %d: %s" (file-name-nondirectory file)
                      (line-number-at-pos) (error-message-string err)))))
    (set-buffer-modified-p nil)
    (setq buffer-file-name nil)
    (buffer-string)))

(defun spolvero-libro-update ()
  "Evaluate every block of the book and write the answers into its files."
  (seq-do (lambda (file)
            (let ((text (spolvero-libro--evaluated file)))
              (with-temp-file file (insert text))
              (message "%s" (file-name-nondirectory file))))
          (spolvero-libro-files)))

(defun spolvero-libro--first-difference (file)
  "Nil if the answers written in FILE are what Emacs answers now.
Otherwise a string: the first line that differs, as written and as evaluated."
  (named-let next ((written (split-string (with-temp-buffer (insert-file-contents file)
                                                           (buffer-string))
                                         "\n"))
                   (now (split-string (spolvero-libro--evaluated file) "\n"))
                   (line 1))
    (cond ((and (null written) (null now)) nil)
          ((and written now (string= (car written) (car now)))
           (next (cdr written) (cdr now) (1+ line)))
          (t (format "%s:%d\n  written: %s\n  now:     %s"
                     (file-name-nondirectory file) line (car written) (car now))))))

(defun spolvero-libro-check ()
  "Exit with an error if some chapter has stale answers (for batch use).
Prints, for each such chapter, the first line that differs."
  (let ((stale (seq-filter #'identity
                           (seq-map #'spolvero-libro--first-difference (spolvero-libro-files)))))
    (princ (if stale (string-join stale "\n") "the book is current"))
    (terpri)
    (kill-emacs (if stale 1 0))))

(provide 'libro)
;;; libro.el ends here
