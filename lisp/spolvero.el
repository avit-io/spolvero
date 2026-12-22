;;; spolvero.el --- A page as a value, and the least edit that shows it  -*- lexical-binding: t; -*-

;; Version: 0.1.0
;; Package-Requires: ((emacs "30.1") (sinopia "0.1.0"))
;; Keywords: lisp, extensions
;; URL: https://github.com/avit-io/spolvero

;;; Commentary:
;; The door of the package: it requires the parts, so that (require 'spolvero) is enough.
;;
;; - `spolvero-lines': from the lines that are there to the lines that should be, an edit
;; - `spolvero-page': the page as a value: what is seen, what a key sends, where the point rests

;;; Code:

(require 'spolvero-lines)
(require 'spolvero-page)

(provide 'spolvero)
;;; spolvero.el ends here
