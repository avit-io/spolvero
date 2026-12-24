;;; lucido-buffer-test.el --- A lucido in a buffer: what is put there for Emacs  -*- lexical-binding: t; -*-

;;; Commentary:
;; Run with:
;;
;;   emacs --batch -Q -L lisp -L ../sinopia/lisp -l test/lucido-buffer-test.el \
;;     -f ert-run-tests-batch-and-exit
;;
;; These open buffers.  What they ask is what Emacs would answer to a person: which command a
;; key runs here, whether this is seen, what is under the pointer.  That Emacs then draws it so
;; is Emacs's, and is not tried here.

;;; Code:

(require 'ert)
(require 'seq)
(require 'subr-x)
(require 'button)
(require 'sinopia-law)
(require 'lucido)
(require 'lucido-buffer)
(require 'lucido-pages (expand-file-name "lucido-pages.el" (file-name-directory (or load-file-name ""))))

(defvar lucido-buffer-test--sent nil "The messages a buffer of these tests was sent, the last first.")

(defun lucido-buffer-test--with (lucido then)
  "Call THEN in a buffer that shows LUCIDO, in the selected window; give what it gives."
  (let ((buffer (generate-new-buffer " lucido-buffer-test")))
    (unwind-protect
        (save-window-excursion
          (switch-to-buffer buffer)
          (lucido-show buffer lucido)
          (setq lucido-buffer-test--sent nil)
          (setq-local lucido-send-function
                      (lambda (message)
                        (setq lucido-buffer-test--sent (cons message lucido-buffer-test--sent))))
          (funcall then))
      (kill-buffer buffer))))

(defun lucido-buffer-test--on (text &optional inside)
  "Put point where TEXT begins in the buffer, or INSIDE characters into it."
  (goto-char (point-min))
  (search-forward text)
  (goto-char (+ (match-beginning 0) (or inside 0))))

(defun lucido-buffer-test--press (key)
  "Do what KEY does where point is, as a person who pressed it; give what was sent."
  (setq lucido-buffer-test--sent nil)
  (let ((last-command-event (aref (kbd key) 0)))
    (execute-kbd-macro (kbd key)))
  (reverse lucido-buffer-test--sent))

(defun lucido-buffer-test--hidden (count)
  "Which of the first COUNT lines of the buffer are not seen: a list of t and nil.
A line is not seen if the newline it begins after is not."
  (save-excursion
    (goto-char (point-min))
    (seq-map (lambda (place)
               (prog1 (and (> place 0) (invisible-p (1- (point))) t)
                 (forward-line 1)))
             (number-sequence 0 (1- count)))))

;;;; The list of Ponteggio, in a buffer

(ert-deftest lucido-buffer-writes-the-text-and-leaves-the-rest-to-emacs ()
  "The buffer has the text of the lucido; what is drawn is in properties, not in it."
  (let ((list (lucido-test--list lucido-test--sections)))
    (lucido-buffer-test--with
     list
     (lambda ()
       (should (equal (buffer-string) (lucido-text list)))
       (should (derived-mode-p 'lucido-mode))
       (should buffer-read-only)
       ;; The names of the columns are above the text, where Emacs shows them.
       (should (string-search "  Garzone    Agente  Canale" (nth 2 header-line-format)))
       (should (eq (nth 1 header-line-format) 'header-line-indent))
       ;; How far in a line is drawn is not in its text.
       (lucido-buffer-test--on "api  /work/api/")
       (should (equal (get-text-property (point) 'line-prefix) nil))
       (lucido-buffer-test--on "claude<2>")
       (should (bolp))
       (should (equal (get-text-property (point) 'line-prefix) "  "))
       (lucido-buffer-test--on "chiede")
       (should (bolp))
       (should (equal (get-text-property (point) 'line-prefix) "    "))
       ;; The details start closed: they are written, and not seen.
       (should (equal (lucido-buffer-test--hidden 9) '(nil nil t t t nil t t nil)))
       (should (member '(lucido . t) buffer-invisibility-spec))))))

(ert-deftest lucido-buffer-knows-where-one-is ()
  "On a line, at its beginning, inside it and at its end, one is on its node."
  (lucido-buffer-test--with
   (lucido-test--list lucido-test--sections)
   (lambda ()
     (lucido-buffer-test--on "claude<2>")
     (should (equal (lucido-ids (lucido-here)) '("/work/api/" "2")))
     (end-of-line)
     (should (equal (lucido-ids (lucido-here)) '("/work/api/" "2")))
     (lucido-buffer-test--on "make lint")
     (should (equal (lucido-ids (lucido-here)) '("/work/api/" "2")))
     (lucido-buffer-test--on "web  /work/web/" 3)
     (should (equal (lucido-ids (lucido-here)) '("/work/web/")))
     (goto-char (point-max))
     (should (equal (lucido-here) nil)))))

(ert-deftest lucido-buffer-keys-are-of-emacs ()
  "A key of a node is a key of Emacs on its text: bound there, with its name, and nowhere else."
  (lucido-buffer-test--with
   (lucido-test--list lucido-test--sections)
   (lambda ()
     ;; On the row of an agent, wherever on it: at its beginning, inside, at its end.
     (seq-do (lambda (move)
               (lucido-buffer-test--on "claude<2>")
               (funcall move)
               (should (eq (key-binding "k") 'lucido-press))
               (should (equal (lucido-buffer-test--press "k") '((close "2"))))
               (should (equal (lucido-buffer-test--press "RET") '((go "2")))))
             (list #'ignore (lambda () (forward-char 30)) #'end-of-line))
     ;; The binding has the name the view gave, where Emacs keeps the name of a binding.
     (lucido-buffer-test--on "claude<2>")
     (should (equal (alist-get ?k (cdr (get-text-property (point) 'keymap)))
                    '("chiudi" . lucido-press)))
     ;; On the title of a space RET is of the space, and k is no key.
     (lucido-buffer-test--on "api  /work/api/")
     (should (equal (lucido-buffer-test--press "RET") '((directory "/work/api/"))))
     (should-not (eq (key-binding "k") 'lucido-press))
     ;; The keys of the mode are those of a list of Emacs.
     (should (equal (seq-map #'key-binding (list (kbd "TAB") "n" "p" "g" "q"))
                    '(lucido-toggle next-line previous-line revert-buffer quit-window))))))

(ert-deftest lucido-buffer-opens-and-closes-without-writing ()
  "TAB closes the fold one is in, and opens it: the text is not touched."
  (lucido-buffer-test--with
   (lucido-test--list lucido-test--sections)
   (lambda ()
     (let ((tick (buffer-chars-modified-tick)))
       ;; On the row of an agent: its detail opens.
       (lucido-buffer-test--on "claude<2>")
       (lucido-toggle)
       (should (equal (lucido-buffer-test--hidden 9) '(nil nil t t t nil nil nil nil)))
       (should (equal (lucido-looking (current-buffer)) '((("/work/api/" "2") . t))))
       ;; On a line of the detail: it is of the agent, and closes; one is on the row.
       (lucido-buffer-test--on "make lint" 4)
       (lucido-toggle)
       (should (equal (lucido-buffer-test--hidden 9) '(nil nil t t t nil t t nil)))
       (should (looking-at-p "claude<2>"))
       ;; On the title of a space: all of it closes, what was open in it too.
       (lucido-toggle)
       (lucido-buffer-test--on "api  /work/api/")
       (lucido-toggle)
       (should (equal (lucido-buffer-test--hidden 9) '(nil t t t t t t t nil)))
       (lucido-toggle)
       (should (equal (lucido-buffer-test--hidden 9) '(nil nil t t t nil nil nil nil)))
       (should (equal tick (buffer-chars-modified-tick))))
     ;; Where there is no fold with something under it, it is said.
     (lucido-buffer-test--on "qwen")
     (should-error (lucido-toggle) :type 'user-error))))

(ert-deftest lucido-buffer-closing-takes-every-window-to-the-head ()
  "A window that was in a body that closes is on its head."
  (lucido-buffer-test--with
   (lucido-test--list lucido-test--sections)
   (lambda ()
     (lucido-buffer-test--on "claude<2>")
     (lucido-toggle)
     (let ((other (split-window)))
       (set-window-point other (save-excursion (lucido-buffer-test--on "make lint" 2) (point)))
       (lucido-buffer-test--on "api  /work/api/")
       (lucido-toggle)
       (should (equal (window-point other) (point-min)))))))

(ert-deftest lucido-buffer-search-opens-what-it-finds ()
  "What hides a body is something isearch can search in and open: an overlay that says how."
  (lucido-buffer-test--with
   (lucido-test--list lucido-test--sections)
   (lambda ()
     (lucido-buffer-test--on "make lint")
     (let ((hiding (seq-filter (lambda (overlay) (overlay-get overlay 'invisible))
                               (overlays-at (point)))))
       (should (equal (length hiding) 1))
       (should (functionp (overlay-get (car hiding) 'isearch-open-invisible)))
       ;; What isearch does when it stops there.
       (funcall (overlay-get (car hiding) 'isearch-open-invisible) (car hiding))
       (should (equal (lucido-looking (current-buffer)) '((("/work/api/" "2") . t))))
       (should-not (invisible-p (1- (pos-bol))))))))

(ert-deftest lucido-buffer-shows-again-what-changed ()
  "Shown another lucido, the buffer has its text, and one is where one was."
  (lucido-buffer-test--with
   (lucido-test--list lucido-test--sections)
   (lambda ()
     (lucido-buffer-test--on "claude<2>" 4)
     (lucido-toggle)
     ;; The agent one is on now works, and one came before it in its space.
     (let* ((changed (list (list "/work/api/" "api  /work/api/"
                                 (list '("0" ["a" "qwen" "testo" "" "fermo" ""] nil)
                                       '("1" ["b" "claude" "terminale" "" "* lavora" "Edit: src/a.el"] nil)
                                       '("2" ["claude<2>" "claude" "testo" "" "* lavora" "Bash: make lint"]
                                         (("fa" "Bash: make lint")))))
                           (nth 1 lucido-test--sections)))
            (list (lucido-test--list changed)))
       (lucido-show (current-buffer) list)
       (should (equal (buffer-string) (lucido-text list)))
       (should (equal (lucido-ids (lucido-here)) '("/work/api/" "2")))
       (should (looking-at-p "de<2>"))
       (should (equal (- (point) (pos-bol)) 4))
       ;; What one opened is open still, and no window was moved to a line it was not on.
       (should (equal (lucido-looking (current-buffer)) '((("/work/api/" "2") . t))))
       ;; The agent goes: one is on what is left nearest to it in its space, the one before.
       (let ((list (lucido-test--list (list (list "/work/api/" "api  /work/api/"
                                                  (seq-take (nth 2 (car changed)) 2))
                                            (nth 1 lucido-test--sections)))))
         (lucido-show (current-buffer) list)
         (should (equal (buffer-string) (lucido-text list)))
         (should (looking-at-p "b  "))
         ;; And is forgotten: if it comes back, it is another, and closed as it starts.
         (should (equal (lucido-looking (current-buffer)) nil)))))))

(ert-deftest lucido-buffer-writes-whole-what-someone-else-touched ()
  "If someone else wrote in the buffer, or one asks with g, the text is written whole."
  (let ((list (lucido-test--list lucido-test--sections)))
    (lucido-buffer-test--with
     list
     (lambda ()
       (let ((inhibit-read-only t))
         (goto-char (point-min))
         (insert "scribble\n"))
       (lucido-show (current-buffer) list)
       (should (equal (buffer-string) (lucido-text list)))
       (let ((inhibit-read-only t))
         (goto-char (point-min))
         (insert "scribble\n"))
       (revert-buffer)
       (should (equal (buffer-string) (lucido-text list)))
       (should (equal (lucido-buffer-test--hidden 9) '(nil nil t t t nil t t nil)))))))

;;;; The other pages, in a buffer

(ert-deftest lucido-buffer-a-button-is-a-button-of-emacs ()
  "A span of class button is a button as Emacs knows one: RET, a click, and going to the next."
  (lucido-buffer-test--with
   (lucido-test--form)
   (lambda ()
     (lucido-buffer-test--on "[Apri]")
     (should (button-at (point)))
     (should (equal (lucido-buffer-test--press "RET") '((open))))
     (should (eq (key-binding [mouse-2]) 'push-button))
     (setq lucido-buffer-test--sent nil)
     (push-button (point))
     (should (equal lucido-buffer-test--sent '((open))))
     (forward-button 1)
     (should (looking-at-p "\\[Annulla\\]"))
     ;; Beside it there is no button, and RET is Emacs's.
     (lucido-buffer-test--on "  [Annulla]")
     (should-not (button-at (point)))
     (should-not (eq (key-binding (kbd "RET")) 'lucido-press)))))

(ert-deftest lucido-buffer-classes-are-faces ()
  "A class has the face the buffer says, or is a face itself; of two, both, the inner first."
  (lucido-buffer-test--with
   (lucido-stack (lucido-line :class 'heading "Titolo")
                 (lucido-line :class 'shadow "ombra " (lucido-span :class 'heading "dentro"))
                 (lucido-line :class 'no-such-class "niente"))
   (lambda ()
     (should (equal (get-text-property (point) 'face) '(bold)))
     (lucido-buffer-test--on "ombra")
     (should (equal (get-text-property (point) 'face) '(shadow)))
     (lucido-buffer-test--on "dentro")
     (should (equal (get-text-property (point) 'face) '(bold shadow)))
     (lucido-buffer-test--on "niente")
     (should (equal (get-text-property (point) 'face) nil))
     ;; A mode says its own, and the page is written again.
     (setq-local lucido-faces '((heading . underline)))
     (revert-buffer)
     (goto-char (point-min))
     (should (equal (get-text-property (point) 'face) '(underline))))))

(ert-deftest lucido-buffer-with-nothing-listening-says-so ()
  "A key pressed in a buffer nothing listens to is refused, and nothing is lost."
  (lucido-buffer-test--with
   (lucido-test--form)
   (lambda ()
     (kill-local-variable 'lucido-send-function)
     (lucido-buffer-test--on "[Apri]")
     (should-error (lucido-press) :type 'user-error))))

;;;; The laws

(defun lucido-buffer-test--trimmed (text)
  "The lines of TEXT with no space at their end, and without those that are empty then."
  (seq-remove #'string-empty-p (seq-map #'string-trim-right (split-string text "\n"))))

(defun lucido-buffer-test--drawn ()
  "What Emacs draws of this buffer, by what it is given: how far in, spaces, what is hidden."
  (mapconcat
   (lambda (position)
     (let ((hides (seq-some (lambda (overlay) (and (overlay-get overlay 'lucido) (overlay-start overlay)))
                            (overlays-at position))))
       (cond ((eql hides position) lucido-closed-mark)
             (hides "")
             (t (concat (and (or (= position (point-min)) (eq (char-before position) ?\n))
                             (get-text-property position 'line-prefix))
                        (pcase (get-text-property position 'display)
                          (`(space :width ,width) (make-string width ?\s))
                          (_ (string (char-after position)))))))))
   (number-sequence (point-min) (1- (point-max))) ""))

(defun lucido-buffer-test--header-drawn ()
  "The names Emacs draws in the header line of this buffer; in batch it draws none.
A % is for Emacs, and says something else, but if there are two."
  (replace-regexp-in-string "%." (lambda (two) (if (equal two "%%") "%" ""))
                            (string-trim (nth 2 header-line-format)) t t))

(defun lucido-buffer-test--first-of (id)
  "The place of the first line of the node of this buffer whose id is ID."
  (seq-position lucido--lines id (lambda (laid id) (member id (lucido-ids (lucido-laid-path laid))))))

(defun lucido-buffer-test--place ()
  "On which line point is, from 0."
  (1- (line-number-at-pos (point) t)))

(defun lucido-buffer-test--seen-position (n)
  "A position of this buffer that is seen, the one N says: also the end of the text."
  (let ((seen (seq-filter (lambda (position)
                            ;; Where a closed body ends one is on its head: Lucido says so.
                            (not (seq-some (lambda (overlay)
                                             (and (overlay-get overlay 'lucido)
                                                  (< (overlay-start overlay) position)
                                                  (<= position (overlay-end overlay))))
                                           (overlays-in (point-min) (point-max)))))
                          (number-sequence (point-min) (point-max)))))
    (nth (% n (length seen)) seen)))

(defun lucido-buffer-test--again-moves-no-one-p (lucido one other)
  "Whether g leaves two windows that show LUCIDO at the positions ONE and OTHER say.
And the text as it was painted, though someone took its looks away."
  (lucido-buffer-test--with
   lucido
   (lambda ()
     (let ((here (lucido-buffer-test--seen-position one))
           (there (lucido-buffer-test--seen-position other))
           (window (split-window))
           (text (buffer-string)))
       (goto-char here)
       (set-window-point window there)
       (with-silent-modifications (set-text-properties (point-min) (point-max) nil))
       (revert-buffer)
       (and (equal-including-properties (buffer-string) text)
            (equal (list (point) (window-point window)) (list here there)))))))

(defconst lucido-buffer-test-laws
  (list
   (sinopia-law
    'lucido-buffer-has-the-text
    "Shown one lucido and then another, the buffer has the text of the last, whatever was before."
    (list (lucido-test--gen 2) (lucido-test--gen 2))
    (lambda (first second)
      (lucido-buffer-test--with
       first
       (lambda ()
         (and (equal (buffer-string) (lucido-text first))
              (progn (lucido-show (current-buffer) second)
                     (equal (buffer-string) (lucido-text second))))))))
   (sinopia-law
    'lucido-buffer-hides-what-is-not-shown
    "A line is not seen in the buffer if and only if it is under a closed fold, also after one is toggled."
    (list (lucido-test--gen 2) (sinopia-gen-nat))
    (lambda (lucido n)
      (lucido-buffer-test--with
       lucido
       (lambda ()
         (let* ((lines (lucido-render lucido))
                (agrees (lambda ()
                          (equal (lucido-buffer-test--hidden (length lines))
                                 (seq-map (lambda (laid)
                                            (not (lucido-shown-p laid (lucido-looking (current-buffer)))))
                                          lines)))))
           (and (funcall agrees)
                (or (null lines)
                    (progn (goto-char (point-min))
                           (forward-line (% n (length lines)))
                           (condition-case nil (lucido-toggle) (user-error nil))
                           (funcall agrees)))))))))
   (sinopia-law
    'lucido-buffer-says-where-each-line-is
    "At the beginning of each line of the buffer one is on the node the line is of, or in it."
    (list (lucido-test--gen 2))
    (lambda (lucido)
      (lucido-buffer-test--with
       lucido
       (lambda ()
         (goto-char (point-min))
         (seq-every-p (lambda (laid)
                        (prog1 (lucido-test--under-p (lucido-here) (lucido-laid-path laid))
                          (forward-line 1)))
                      (lucido-render lucido))))))
   (sinopia-law
    'lucido-buffer-draws-what-is-seen
    "What Emacs is given to draw is what `lucido-seen' says one sees, line by line."
    (list (sinopia-gen-one-of (list (lucido-test--gen 2) (lucido-test--gen-list))))
    (lambda (lucido)
      (lucido-buffer-test--with
       lucido
       (lambda ()
         (equal (lucido-buffer-test--trimmed (lucido-buffer-test--drawn))
                (lucido-buffer-test--trimmed
                 (string-join (nthcdr (if (lucido-header lucido) 1 0)
                                      (split-string (lucido-seen lucido) "\n"))
                              "\n")))))))
   (sinopia-law
    'lucido-buffer-names-are-read-as-they-are
    "The names of the columns are read above as the view says them, whatever is in them."
    (list (sinopia-gen-list (sinopia-gen-element '("Garzone" "100%" "% done" "5%d" "In breve"))))
    (lambda (names)
      (or (null names)
          (lucido-buffer-test--with
           (lucido-table :columns names (lucido-row "a" "b"))
           (lambda () (equal (split-string (lucido-buffer-test--header-drawn) "  +") names))))))
   (sinopia-law
    'lucido-buffer-goes-to-the-first-line-of-a-node
    "Sent to a node by its id one is on its first line; if a closed fold hides it, on the head of that fold."
    (list (lucido-test--gen-list) (sinopia-gen-nat))
    (lambda (list n)
      (let* ((page (lucido-stack (lucido-line "top")
                                 (lucido-stack :id 'group (lucido-line :id 7 "seven") (lucido-line "last"))
                                 list))
             (ids '(group 7 "/work/api/" "1" "2" "/work/web/" "3"))
             (id (nth (% n (length ids)) ids)))
        (lucido-buffer-test--with
         page
         (lambda ()
           ;; A space is closed, if it is there and has something under it.
           (when (> n 6)
             (lucido-goto-id "/work/api/")
             (condition-case nil (lucido-toggle) (user-error nil)))
           (goto-char (point-min))
           (let ((first (lucido-buffer-test--first-of id))
                 (there (lucido-goto-id id)))
             (if (null first)
                 (and (not there) (= (point) (point-min)))
               (let* ((laid (nth first lucido--lines))
                      (on (nth (lucido-buffer-test--place) lucido--lines)))
                 (and there
                      (not (invisible-p (point)))
                      (if (lucido-shown-p laid (lucido-looking (current-buffer)))
                          (eq on laid)
                        (and (assoc (car (lucido-laid-head on)) (lucido-laid-under laid)) t)))))))))))
   (sinopia-law
    'lucido-buffer-narrowed-one-stays-on-one-s-line
    "Narrowed to a line that stays, shown another lucido one is still on it."
    (list (lucido-test--gen-list) (lucido-test--gen-list) (sinopia-gen-nat))
    (lambda (one other n)
      (lucido-buffer-test--with
       one
       (lambda ()
         (let* ((shown (seq-filter (lambda (place) (lucido-shown-p (nth place lucido--lines) nil))
                                   (number-sequence 0 (1- (length lucido--lines)))))
                (stays (seq-filter
                        (lambda (place)
                          (seq-some (lambda (laid)
                                      (and (lucido-shown-p laid nil)
                                           (equal (lucido-laid-path laid)
                                                  (lucido-laid-path (nth place lucido--lines)))))
                                    (lucido-render other)))
                        shown)))
           (or (null stays)
               (let ((path (lucido-laid-path (nth (nth (% n (length stays)) stays) lucido--lines))))
                 (goto-char (point-min))
                 (forward-line (nth (% n (length stays)) stays))
                 (narrow-to-region (pos-bol) (1+ (pos-eol)))
                 (lucido-show (current-buffer) other)
                 (equal (lucido-laid-path (nth (lucido-buffer-test--place) lucido--lines)) path))))))))
   (sinopia-law
    'lucido-buffer-written-again-moves-no-one
    "Written again because one asked, with g, the text is as it was painted and each point where it was, in two windows."
    (list (lucido-test--gen 2) (sinopia-gen-nat) (sinopia-gen-nat))
    #'lucido-buffer-test--again-moves-no-one-p))
  "The laws of a lucido in a buffer.")

(seq-do #'sinopia-law-ert lucido-buffer-test-laws)

(provide 'lucido-buffer-test)
;;; lucido-buffer-test.el ends here
