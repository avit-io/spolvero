;;; lucido-buffer.el --- A lucido in a buffer: what is put there for Emacs  -*- lexical-binding: t; -*-

;; Package-Requires: ((emacs "30.1") (sinopia "0.1.0"))

;;; Commentary:
;; A lucido says what is on a page (`lucido').  This file takes it to a buffer.  It decides
;; nothing of what is there: it writes the text, and gives Emacs, for each stretch of it, what
;; Emacs needs to show it and to let one act on it.  What Emacs has is used as it is:
;;
;;   how far in a line is drawn   the property `line-prefix', as `org-indent-mode' does
;;   a closed fold                an overlay that is `invisible', as outline does: the dots
;;                                are drawn by Emacs, C-s searches in it and opens it
;;   the names of the columns     the header line, as `tabulated-list-mode' does
;;   what a class looks like      the property `face', a list that Emacs merges
;;   the keys of a node           the property `keymap', each binding with its name
;;   a button                     a button of Emacs: RET, a click, `forward-button'
;;
;; The text is written by what changed, a line at a time (`spolvero-lines-edit'), and changes
;; in one place, `sinopia-edit-apply'.  Opening and closing writes nothing.
;;
;; A key of a node sends a message.  Who listens is said by the buffer, in
;; `lucido-send-function': here no one does.
;;
;; Why each thing is done this way, and what was left aside: docs/decisioni.org.

;;; Code:

(require 'seq)
(require 'subr-x)
(require 'button)
(require 'sinopia-edit)
(require 'spolvero-lines)
(require 'lucido)

(defcustom lucido-faces
  '((heading . bold)
    (cut . shadow))
  "The face of a class, for the classes that are not faces themselves.
An alist.  A class that is not here and is the name of a face has that face; one
that is neither has none.  A mode that has classes of its own adds them, in its
buffers."
  :type '(alist :key-type symbol :value-type face)
  :group 'lucido)

(defvar-local lucido-send-function nil
  "The function that is given the message a key of a node sends, in this buffer.
It is called with the message alone.  If it is nil no one listens, and a key
that would send is refused.")

(defvar-local lucido--lucido nil "The lucido this buffer shows.")
(defvar-local lucido--lines nil "Its lines, as `lucido-render' gives them.")
(defvar-local lucido--painted nil "Its lines as they are written: strings.")
(defvar-local lucido--style nil "What they were painted with.")
(defvar-local lucido--tick nil "The tick of the text as it was left.")
(defvar-local lucido--looking nil
  "How one is looking at this buffer: the folds a person opened and closed.")

;;;; A line as it is written

(defun lucido--face (classes faces)
  "The faces of CLASSES, the innermost first, by the alist FACES; nil if none.
A class is given the face FACES says, or is a face itself."
  (seq-filter #'identity
              (seq-map (lambda (class)
                         (let ((says (assq class faces)))
                           (cond (says (cdr says))
                                 ((facep class) class))))
                       classes)))

(defun lucido--keymap (handlers button)
  "A keymap with the key of each of HANDLERS bound to `lucido-press'.
Each binding has the name of its handler, where Emacs keeps the name of a
binding.  If BUTTON, the keys of a button of Emacs are under them.  No message
is in it: two texts with the same keys have keymaps that are `equal'."
  (let ((map (make-sparse-keymap)))
    (when button (set-keymap-parent map button-map))
    (seq-do (pcase-lambda (`(on ,key ,name ,_))
              (keymap-set map key (cons name #'lucido-press)))
            handlers)
    map))

(defun lucido--wider (text folds)
  "TEXT, spaces, drawn wider by as many columns as FOLDS folds are drawn in.
It is the first of them that is: the text is as it was."
  (concat (propertize (substring text 0 1)
                      'display `(space :width ,(1+ (* folds lucido-indent))))
          (substring text 1)))

(defun lucido-paint (laid faces)
  "The line LAID as it is written in a buffer: a string with no newline.
Each piece has the path of its node, as the property `lucido-path', and the
handlers that hold on it, as `lucido-on', with a keymap of their keys; the
faces of its classes, by the alist FACES; and, if the line is under a fold, how
far in it is drawn.  A piece of class `button' is a button of Emacs, and spaces
that are to be drawn wider are."
  (let ((prefix (make-string (* (lucido-laid-depth laid) lucido-indent) ?\s)))
    (mapconcat
     (pcase-lambda (`(,text ,classes ,path ,keys . ,wider))
       (let ((face (lucido--face classes faces))
             (button (and (memq 'button classes) t)))
         (apply #'propertize (if wider (lucido--wider text (car wider)) text)
                (append (list 'lucido-path path)
                        (and keys (list 'lucido-on keys 'keymap (lucido--keymap keys button)))
                        (and face (list 'face face))
                        (and button (list 'button '(t) 'category 'default-button
                                          'action #'lucido-push))
                        (and (not (string-empty-p prefix))
                             (list 'line-prefix prefix 'wrap-prefix prefix))))))
     (lucido-laid-pieces laid)
     "")))

;;;; Where one is

(defun lucido--at (position property)
  "The value of PROPERTY for one who is at POSITION in this buffer.
That of the character there, or else of the one before it on the line: at the
end of a line one is still on it.  It is the way Emacs finds the keymap."
  (or (get-text-property position property)
      (and (> position (save-excursion (goto-char position) (pos-bol)))
           (get-text-property (1- position) property))))

(defun lucido--laid-at (position)
  "The line of the lucido that is at POSITION in this buffer, or nil."
  (nth (1- (line-number-at-pos position t)) lucido--lines))

(defun lucido-here (&optional position)
  "The path of the node one is on at POSITION, or at point; nil after the text.
Its ids say what it is, and whose: see `lucido-ids'.  On an empty line it is
the line."
  (let ((position (or position (point))))
    (or (lucido--at position 'lucido-path)
        (lucido-laid-path (lucido--laid-at position)))))

;;;; The keys

(defun lucido-press-at (position key)
  "Send what KEY sends at POSITION in this buffer.
KEY is as Emacs writes it.  A key that sends nothing there is a `user-error',
and so is one that no one listens to."
  (let ((handler (seq-find (lambda (handler) (equal (nth 1 handler) key))
                           (lucido--at position 'lucido-on))))
    (cond ((null handler) (user-error "Here %s does nothing" key))
          ((null lucido-send-function) (user-error "Nothing listens to this buffer"))
          (t (funcall lucido-send-function (nth 3 handler))))))

(defun lucido-press ()
  "Send what the key just pressed sends where point is.
It is the command the keys of the nodes are bound to: what each does is said by
the name of its binding, and by who listens to this buffer."
  (interactive)
  ;; A click is where the pointer is, not where point was.
  (when (mouse-event-p last-input-event) (mouse-set-point last-input-event))
  (lucido-press-at (point) (key-description (this-single-command-keys))))

(defun lucido-push (button)
  "Do what RET does on BUTTON: the action of a button of a lucido."
  (lucido-press-at (button-start button) "RET"))

;;;; What is seen

(defun lucido--starts (painted start)
  "Where each of the lines PAINTED begins, the first at START: a vector.
It has one more than the lines: where the text ends."
  (vconcat (reverse (seq-reduce (lambda (starts line) (cons (+ (car starts) (length line) 1) starts))
                                painted (list start)))))

(defun lucido--holders ()
  "Who has a point in this buffer: `buffer', and each window that shows it."
  (cons 'buffer (get-buffer-window-list (current-buffer) nil t)))

(defun lucido--point (holder)
  "The point of HOLDER, `buffer' or a window."
  (if (windowp holder) (window-point holder) (point)))

(defun lucido--go (holder position)
  "Put the point of HOLDER, `buffer' or a window, at POSITION."
  (if (windowp holder) (set-window-point holder position) (goto-char position)))

(defun lucido--hide ()
  "Hide in this buffer the bodies of the folds that are closed, and no more.
Each with an overlay that isearch can search in, and open.  A point that was in
a body that is hidden now is on the head of its fold: Emacs takes out of what
is not seen the point of the selected window alone, and to its edge."
  (save-restriction
    (widen)
    (remove-overlays (point-min) (point-max) 'lucido t)
    (let ((starts (lucido--starts lucido--painted (point-min)))
          (holders (lucido--holders)))
      (seq-do (pcase-lambda (`(,path ,head ,last))
                ;; From the end of the head to the end of the last line under it: the newline
                ;; that ends the head is hidden, and the one that ends the body is not.
                (let* ((from (1- (aref starts (1+ head))))
                       (to (1- (aref starts (1+ last))))
                       (overlay (make-overlay from to)))
                  (overlay-put overlay 'lucido t)
                  (overlay-put overlay 'lucido-fold path)
                  (overlay-put overlay 'invisible 'lucido)
                  (overlay-put overlay 'isearch-open-invisible #'lucido--found)
                  (overlay-put overlay 'evaporate t)
                  (seq-do (lambda (holder)
                            (when (and (> (lucido--point holder) from)
                                       (<= (lucido--point holder) to))
                              (lucido--go holder (aref starts head))))
                          holders)))
              (lucido-closed-spans lucido--lines lucido--looking)))))

(defun lucido--found (overlay)
  "Open the fold OVERLAY hides: isearch stopped on something in it."
  (with-current-buffer (overlay-buffer overlay)
    (setq lucido--looking (lucido-chosen (overlay-get overlay 'lucido-fold) t lucido--looking))
    (lucido--hide)))

(defun lucido-looking (buffer)
  "How one is looking at BUFFER: the folds a person opened and closed, by path."
  (buffer-local-value 'lucido--looking buffer))

(defun lucido-toggle ()
  "Open the fold one is on, or close it; inside one, close it.
The text is not written again: what is under a closed fold is there, and is not
seen."
  (interactive)
  (let ((laid (or (lucido--laid-at (point)) (user-error "Nothing to open or close here"))))
    (setq lucido--looking
          (lucido-flipped
           (cond ((lucido-laid-full-p laid) (lucido-laid-head laid))
                 ((lucido-laid-head laid) (user-error "Nothing more is under this"))
                 ((car (last (lucido-laid-under laid))))
                 (t (user-error "Nothing to open or close here")))
           lucido--looking))
    (lucido--hide)))

;;;; Writing

(defun lucido--where (position)
  "On which line POSITION is, and how far into it: (PLACE COLUMN), or `end'.
PLACE is counted from 0.  It is `end' after the last line, and nil if there was
no line."
  (let ((place (1- (line-number-at-pos position t))))
    (cond ((nth place lucido--lines)
           (list place (- position (save-excursion (goto-char position) (pos-bol)))))
          (lucido--lines 'end))))

(defun lucido--header-line (lucido)
  "What the header line of a buffer that shows LUCIDO is; nil if it names nothing.
The names of its columns, where the rows are, and after what Emacs puts before
the text of a window.  To Emacs a % there says something else, if there are not
two."
  (let ((names (lucido-header lucido)))
    (and names
         (list "" 'header-line-indent (string-replace "%" "%%" (lucido-laid-seen names))))))

(defun lucido-show (buffer lucido)
  "Make BUFFER show LUCIDO, and give BUFFER.
If its text is the one that was left, only the lines that changed are written;
if someone else wrote in it, or the way it is painted changed, it is written
whole.  A point that was on a line that is still there, of the buffer or of a
window, is on it, as far into it as it was; one whose line is gone is where
`lucido-rest' says.  Only if someone else wrote is it not known where the points
were.  What was closed is closed still.  BUFFER is put in `lucido-mode' if it is
in no mode made of it."
  (with-current-buffer buffer
    (unless (derived-mode-p 'lucido-mode) (lucido-mode))
    (let* ((lines (lucido-render lucido))
           (style (list lucido-faces lucido-indent))
           (painted (seq-map (lambda (laid) (lucido-paint laid lucido-faces)) lines))
           ;; The text says where the points are if it is the one that was left, however it
           ;; was painted; only what changed is written if it was painted this way too.
           (ours (and lucido--tick (eql lucido--tick (buffer-chars-modified-tick))))
           (olds lucido--lines)
           (holders (lucido--holders))
           (were (seq-map (lambda (holder) (and ours (lucido--where (lucido--point holder))))
                          holders)))
      (save-restriction
        (widen)
        (let ((inhibit-read-only t))
          ;; The last line has its newline: the text is the lines and, after them, nothing.
          (sinopia-edit-apply
           (if (and ours (equal lucido--style style))
               (spolvero-lines-edit (append lucido--painted '("")) (append painted '(""))
                                    (point-min))
             (sinopia-edit (point-min) (point-max)
                           (spolvero-lines-text (append painted '(""))))))))
      (setq lucido--lucido lucido
            lucido--lines lines
            lucido--painted painted
            lucido--style style
            lucido--tick (buffer-chars-modified-tick)
            lucido--looking (lucido-kept lines lucido--looking))
      (setq header-line-format (lucido--header-line lucido))
      (let ((starts (lucido--starts painted (save-restriction (widen) (point-min)))))
        (seq-mapn
         (lambda (holder was)
           (pcase was
             ('end (lucido--go holder (aref starts (length lines))))
             (`(,place ,column)
              (let ((rest (lucido-rest olds lines place)))
                (when rest
                  ;; On the line it was on, as far into it as it was; on another, at its
                  ;; beginning.
                  (let ((there (+ (aref starts rest)
                                  (if (equal (lucido-laid-of (nth rest lines))
                                             (lucido-laid-of (nth place olds)))
                                      (min column (length (nth rest painted)))
                                    0))))
                    (unless (= there (lucido--point holder))
                      (lucido--go holder there))))))))
         holders were))
      (lucido--hide))
    buffer))

(defun lucido-goto-id (id)
  "Put point on the first line of the node of this buffer whose id is ID.
The point of the buffer, and that of the window one is in if it shows this
buffer.  If a closed fold hides that line it is on the head of the fold: who
closed it did not ask to see it.  It gives whether such a node is there."
  (let ((place (seq-position lucido--lines id
                             (lambda (laid id)
                               (member id (lucido-ids (lucido-laid-path laid)))))))
    (when place
      (let ((there (aref (lucido--starts lucido--painted (save-restriction (widen) (point-min)))
                         place)))
        (goto-char there)
        (when (eq (window-buffer (selected-window)) (current-buffer))
          (set-window-point (selected-window) there)))
      (lucido--hide))
    (and place t)))

;;;; The mode

(defun lucido-shown-in-p (buffer)
  "Whether BUFFER shows a lucido."
  (and (buffer-local-value 'lucido--lucido buffer) t))

(defun lucido-show-again (&rest _)
  "Write whole the lucido this buffer shows: someone asked, with g.
For `revert-buffer-function'."
  (when lucido--lucido
    ;; As if it was painted in no known way: what someone did to its looks is written over, and
    ;; where the points are is known all the same.
    (setq lucido--style nil)
    (lucido-show (current-buffer) lucido--lucido)))

(defvar-keymap lucido-mode-map
  :doc "The keys of a buffer that shows a lucido, under those of its nodes.
TAB opens and closes the fold one is on; n and p go to the line after and to the
one before, as in a list of Emacs; g writes the page again, q leaves it."
  "TAB" #'lucido-toggle
  "n" #'next-line
  "p" #'previous-line)

(define-derived-mode lucido-mode special-mode "Lucido"
  "The mode of the buffers that show a lucido.
The text is of who wrote the view: it is read, and not written in.
\\<lucido-mode-map>\\[lucido-toggle] opens and closes the fold one is on.  The keys of a node hold on
its text, each with its name.  An application has a mode made of this one."
  (setq truncate-lines t)
  (buffer-disable-undo)
  ;; What is hidden is said with dots, which are Emacs's to draw, and the user's to change.
  (add-to-invisibility-spec '(lucido . t))
  (header-line-indent-mode)
  (setq-local revert-buffer-function #'lucido-show-again))

(provide 'lucido-buffer)
;;; lucido-buffer.el ends here
