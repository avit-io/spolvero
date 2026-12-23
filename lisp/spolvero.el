;;; spolvero.el --- The Elm architecture in a buffer of Emacs, on top of Sinopia  -*- lexical-binding: t; -*-

;; Version: 0.1.0
;; Package-Requires: ((emacs "30.1") (sinopia "0.1.0"))
;; Keywords: lisp, extensions
;; URL: https://github.com/avit-io/spolvero

;;; Commentary:
;; The door of the package: it requires the parts, so that (require 'spolvero) is enough.
;;
;; - `spolvero-lines': from the lines that are there to the lines that should be, an edit
;; - `spolvero-page': the page as a value: what is seen, what a key sends, where the point rests
;; - `spolvero-layout': the components: what is on a page, and not where
;; - `spolvero-app': an application as a value: a model, its messages, how they change it
;; - `spolvero-shell': the one place where an application touches Emacs

;;; Code:

(require 'spolvero-lines)
(require 'lucido)
(require 'lucido-buffer)
(require 'spolvero-page)
(require 'spolvero-layout)
(require 'spolvero-app)
(require 'spolvero-shell)

(provide 'spolvero)
;;; spolvero.el ends here
