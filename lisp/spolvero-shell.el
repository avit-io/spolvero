;;; spolvero-shell.el --- The shell: the one place where an application touches Emacs  -*- lexical-binding: t; -*-

;; Package-Requires: ((emacs "30.1") (sinopia "0.1.0"))

;;; Commentary:
;; An application (`spolvero-app') is a value: a model, how a message changes it, how it is
;; shown.  This file is its shell, one for all applications.  It gives it a buffer, writes in
;; it the page the application describes, turns a key into the message the page says it
;; sends, performs its commands and brings back the message each ends with.
;;
;; There is one door: `spolvero-shell-send'.  A key, the end of a command, whatever happens
;; becomes a message and waits its turn; when none is left the page is described once, and
;; written.  There is no loop of ours: the turns are given by Emacs.
;;
;; The buffer is written by what changed (`spolvero-page-edit'), and the text changes in one
;; place, `sinopia-edit-apply'.  Then each point, that of the buffer and that of every window
;; that shows it, is put where the page says it rests (`spolvero-page-rest'), if it is not
;; there already.  Anyone can write in a buffer: if someone else did, the shell sees that the
;; text is not the one it left, and writes it whole.
;;
;; The keys are Emacs's.  Each line carries a keymap with its keys, all bound to one command,
;; `spolvero-shell-press': no message is in the buffer, and what a key sends is asked of the
;; page, where the point is.  A key the line does not have falls to what it does anywhere, and
;; then to Emacs: moving, searching and leaving are not remade here.
;;
;; A command is a plan of Sinopia, done by `sinopia-effect-perform-later': Emacs is free while
;; it runs, and killing the buffer stops it.  What a plan says is said in the echo area; a
;; person it asks answers in the minibuffer.
;;
;; An application that has gestures of its own, commands of Emacs it had before, gives a mode
;; made of `spolvero-shell-mode': its keys are under those of the page, and it may paint its
;; own way (`spolvero-shell-paint-function').
;;
;; What an application listens to is said by its model (`spolvero-app-subscriptions').  After
;; every turn the shell ends the sources the model has no more and begins the new ones; how one
;; begins to listen to a source is in `spolvero-shell-sources', where who has a source of its
;; own adds it.  What a source says is not told when it says it: a hook runs in the middle of
;; what someone else is doing.  It is told soon after, once for each source, with what it said
;; last, and all in one turn: one page is written, however many spoke.
;;
;; What fails is said, and nothing stops: a message whose update fails (`spolvero-app-take'), a
;; view that gives no page, an order that cannot be carried out.  The messages that wait are
;; taken in all the same.

;;; Code:

(require 'cl-lib)
(require 'derived)
(require 'seq)
(require 'subr-x)
(require 'sinopia-sum)
(require 'sinopia-edit)
(require 'sinopia-effect)
(require 'spolvero-lines)
(require 'spolvero-page)
(require 'spolvero-app)
(require 'lucido)
(require 'lucido-buffer)

(defgroup spolvero nil
  "Applications in a buffer, as values."
  :group 'applications)

(defcustom spolvero-shell-tone-faces
  '((neutral . nil)
    (good . success)
    (caution . warning)
    (bad . error)
    (muted . shadow))
  "The face of each tone, for every application.
An application says what a piece of text means; this says how that looks."
  :type '(alist :key-type symbol :value-type (choice face (const nil))))

(defcustom spolvero-shell-role-faces
  '((heading-line . bold))
  "The face added to every span of a line, by the role of the line."
  :type '(alist :key-type symbol :value-type face))

(defvar spolvero-shell-mode-map)

(defvar-local spolvero-shell-paint-function #'spolvero-shell-paint
  "The function that makes of a line the string written for it in this buffer.
It is called with the line, the alist of the faces of the tones and that of the
roles, and gives a string with no newline: see `spolvero-shell-paint', which it
is if a mode does not say otherwise.  A mode of one's own sets it to paint what
the tones do not say.")

(defvar-local spolvero-shell--app nil "The application of this buffer.")
(defvar-local spolvero-shell--model nil "Its model, now.")
(defvar-local spolvero-shell--page nil "The page that was written in this buffer last.")
(defvar-local spolvero-shell--style nil "The faces it was written with.")
(defvar-local spolvero-shell--tick nil "The tick of the text as the shell left it.")
(defvar-local spolvero-shell--waiting nil
  "What waits to be taken in, the oldest first: functions from the model to a step.")
(defvar-local spolvero-shell--taking nil "Non-nil while what waits is being taken in.")
(defvar-local spolvero-shell--works nil "The buffers of the plans of this buffer that run.")
(defvar-local spolvero-shell--said nil "What a plan of this buffer said last: its question.")
(defvar-local spolvero-shell--listening nil
  "What this buffer listens to.
An alist from a source to the function that ends it.")
(defvar-local spolvero-shell--refused nil
  "The sources of the model that could not begin: they were said, once.")
(defvar-local spolvero-shell--heard nil
  "What was heard and not yet told: an alist from a source to what it said last.")
(defvar-local spolvero-shell--soon nil "The timer that tells what was heard, if one waits.")
(defvar-local spolvero-shell--resting nil
  "The id of the line an order said the point is to rest on.
It is kept until the page is written.")

;;;; Painting: a line as it is written

(defun spolvero-shell--keymap (actions &optional parent)
  "A keymap with the key of each of ACTIONS bound to `spolvero-shell-press'.
PARENT, if given, is the keymap it falls back on.  No message is in it: two
lines with the same keys have keymaps that are `equal'."
  (let ((map (make-sparse-keymap)))
    (when parent (set-keymap-parent map parent))
    (seq-do (lambda (action) (keymap-set map (nth 1 action) #'spolvero-shell-press)) actions)
    map))

(defun spolvero-shell-paint (line &optional tones roles)
  "LINE as it is written in a buffer: a string with no newline.
Each span has the face of its tone, by the alist TONES, and that of the role of
the line, by the alist ROLES.  A line with an id has it on its text, as the
property `spolvero-id'; one with actions has a keymap with their keys, and if
one is a key of the mouse the line is lit under the pointer."
  (pcase-let* ((`(laid (,role) ,id ,spans ,actions) line)
               (role-face (alist-get role roles))
               (text (apply #'concat
                            (seq-map (pcase-lambda (`(span (,tone) ,text))
                                       (let ((faces (seq-filter #'identity
                                                                (list (alist-get tone tones)
                                                                      role-face))))
                                         (if faces (propertize text 'face faces) text)))
                                     spans))))
    (apply #'propertize text
           (append (and id (list 'spolvero-id (car id)))
                   (and actions (list 'keymap (spolvero-shell--keymap actions)))
                   ;; A line a click does something on says so under the pointer, and the
                   ;; click that follows a link is its click.
                   (and (seq-some (lambda (action) (string-search "mouse-" (nth 1 action))) actions)
                        (list 'mouse-face 'highlight 'follow-link t))))))

;;;; Where a point is, by the page

(defun spolvero-shell-id-at (position &optional buffer)
  "The id of the line at POSITION in BUFFER, by the page written in it; or nil.
BUFFER is the current one if not given.  It is nil on a line the point cannot
rest on.  The line is known by its number: it is the page that says its id."
  (with-current-buffer (or buffer (current-buffer))
    (and spolvero-shell--page
         (spolvero-line-id (nth (1- (line-number-at-pos position t))
                                (spolvero-page-lines spolvero-shell--page))))))

(defun spolvero-shell-id-at-point ()
  "The id of the line the point is on, by the page of this buffer; or nil."
  (spolvero-shell-id-at (point)))

(defun spolvero-shell--position (id page)
  "Where the line of PAGE with ID begins in this buffer, which shows PAGE; or nil."
  (let ((place (seq-position (seq-map #'spolvero-line-id (spolvero-page-lines page)) id)))
    (and place
         (save-excursion
           (save-restriction
             (widen)
             (goto-char (point-min))
             (forward-line place)
             (point))))))

;;;; Writing: the one place where the buffer of an application changes

(defun spolvero-shell--ours-p ()
  "Whether the text of this buffer is the one the shell left."
  (and spolvero-shell--page (eql spolvero-shell--tick (buffer-chars-modified-tick))))

(defun spolvero-shell--write (page)
  "Make this buffer show PAGE, and put each point where it rests.
If the text is the one the shell left, only what changed is written; if someone
else wrote in it, or the way it is painted changed, it is written whole.  The
points are that of the buffer and that of every window that shows it."
  (let* ((style (list spolvero-shell-paint-function
                      spolvero-shell-tone-faces spolvero-shell-role-faces))
         (paint (lambda (line) (apply (car style) line (cdr style))))
         (ours (and (spolvero-shell--ours-p) (equal spolvero-shell--style style)))
         (last (or spolvero-shell--page spolvero-page-empty))
         (holders (cons 'buffer (get-buffer-window-list (current-buffer) nil t)))
         (at (lambda (holder) (if (windowp holder) (window-point holder) (point))))
         (go (lambda (holder position)
               (if (windowp holder) (set-window-point holder position) (goto-char position))))
         ;; On which line each point is, before anything changes.  In a text that is not
         ;; ours the number of a line says nothing: what is left is the id written on it.
         (ids (seq-map (lambda (holder)
                         (let ((position (funcall at holder)))
                           (cond ((spolvero-shell--ours-p) (spolvero-shell-id-at position))
                                 (spolvero-shell--page
                                  (get-text-property (min position (max (point-min) (1- (point-max))))
                                                     'spolvero-id)))))
                       holders)))
    (save-restriction
      (widen)
      (let ((inhibit-read-only t))
        (sinopia-edit-apply
         (if ours
             (spolvero-page-edit last page paint (point-min))
           (sinopia-edit (point-min) (point-max)
                         (spolvero-lines-text (seq-map paint (spolvero-page-lines page))))))))
    (setq spolvero-shell--page page
          spolvero-shell--style style
          spolvero-shell--tick (buffer-chars-modified-tick))
    ;; The keys that hold anywhere are the buffer's; those of a line are on its text.  Under
    ;; them are those of the mode, which is the one of the shell or one made of it.
    (use-local-map (spolvero-shell--keymap (spolvero-page-anywhere page)
                                           (symbol-value (derived-mode-map-name major-mode))))
    (seq-mapn
     (lambda (holder id)
       (let ((rest (car (if id
                            (spolvero-page-rest last page id)
                          ;; A text written whole: the first line the point can rest on.
                          (and (not ours) (seq-take (spolvero-page-ids page) 1))))))
         (cond ((and rest (not (equal (spolvero-shell-id-at (funcall at holder)) rest)))
                (funcall go holder (spolvero-shell--position rest page)))
               ((and (not rest) (not ours)) (funcall go holder (point-min))))))
     holders ids)
    ;; An order said where: the point of the buffer goes there, and that of the window one
    ;; is in, if it shows this buffer.  The other windows keep theirs.
    (let ((position (and spolvero-shell--resting
                         (spolvero-shell--position spolvero-shell--resting page))))
      (setq spolvero-shell--resting nil)
      (when position
        (goto-char position)
        (when (eq (window-buffer (selected-window)) (current-buffer))
          (set-window-point (selected-window) position))))))

;;;; One door: every message enters here, one at a time

(defun spolvero-shell--enter (buffer &rest make-steps)
  "Hand BUFFER things to take in, in order.
Each of MAKE-STEPS makes a step of the model of then.  What comes while
something is being taken in waits its turn.  When nothing is left the page is
described once, and written, and what the model listens to is listened to; what
came in the meantime is taken in then.  If an order kills BUFFER all is over."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (setq spolvero-shell--waiting (append spolvero-shell--waiting make-steps))
      (unless spolvero-shell--taking
        (setq spolvero-shell--taking t)
        (unwind-protect
            (spolvero-shell--take-in buffer)
          (when (buffer-live-p buffer)
            (with-current-buffer buffer
              (setq spolvero-shell--taking nil
                    spolvero-shell--waiting nil))))))))

(defun spolvero-shell--take-in (buffer)
  "Take in what waits in BUFFER, the current one; then show it, and listen.
And again if something came as it was shown, or as one began to listen."
  (while (and (buffer-live-p buffer) spolvero-shell--waiting)
    (let ((step (funcall (car spolvero-shell--waiting) spolvero-shell--model)))
      (setq spolvero-shell--waiting (cdr spolvero-shell--waiting)
            spolvero-shell--model (spolvero-step-model step))
      ;; When its buffer is killed Emacs is in another: nothing of this one is there to do.
      (seq-do (lambda (order)
                (when (buffer-live-p buffer) (spolvero-shell--carry-out buffer order)))
              (spolvero-step-orders step))))
  (when (buffer-live-p buffer)
    (spolvero-shell--describe)
    (spolvero-shell--listen)
    (when (and (buffer-live-p buffer) spolvero-shell--waiting)
      (spolvero-shell--take-in buffer))))

(defun spolvero-shell--show (lucido)
  "Make this buffer show LUCIDO, which the view of its application gave.
How it is shown is Lucido's (`lucido-show'): here the keys of its nodes are
given the door, and an order that said where to rest is carried out."
  (let ((buffer (current-buffer)))
    (setq-local lucido-send-function (lambda (message) (spolvero-shell-send buffer message))))
  (lucido-show (current-buffer) lucido)
  (setq spolvero-shell--page nil)
  (let ((id spolvero-shell--resting))
    (setq spolvero-shell--resting nil)
    (when id (lucido-goto-id id))))

(defun spolvero-shell--describe ()
  "Show what the application of this buffer shows of its model.
A lucido, or for now a page of before.  A view that signals an error, or gives
what is neither, or what cannot be painted, is said, and what was shown stays:
the model is the new one all the same."
  (condition-case-unless-debug condition
      (pcase (spolvero-app-page spolvero-shell--app spolvero-shell--model)
        ((and page `(page . ,_)) (spolvero-shell--write page))
        (lucido (spolvero-shell--show lucido)))
    (error (message "The page failed: %s" (error-message-string condition)))))

(defun spolvero-shell-send (buffer message)
  "Bring MESSAGE to the application of BUFFER.
It is the one way in: a key, the end of a command, and whoever has a message of
its own, as a timer or a filter, send it here.  If BUFFER is gone nothing is
done."
  (spolvero-shell--enter
   buffer (lambda (model) (spolvero-app-take spolvero-shell--app model message))))

;;;; The orders

(defun spolvero-shell--carry-out (buffer order)
  "Carry out ORDER for the application of BUFFER.
It is a command to perform, a word to say, a line for the point to rest on,
which waits for the page to be written, or a function of Emacs to call: for
what it does, or for the message it gives.  One that cannot be carried out is
said, and does not stop those after it; nor does one the person leaves, with
C-g."
  (condition-case-unless-debug condition
      (sinopia-case spolvero-order order
                    (lambda (steps) (spolvero-shell--perform buffer steps))
                    (lambda (text) (message "%s" text))
                    (lambda (id)
                      (with-current-buffer buffer (setq spolvero-shell--resting id)))
                    (lambda (function) (with-current-buffer buffer (funcall function)))
                    (lambda (function)
                      (spolvero-shell-send buffer
                                           (with-current-buffer buffer (funcall function)))))
    ;; C-g is no error: it leaves this order, and the page is still to be written.
    (quit (message "Quit"))
    (error (message "An order failed: %s" (error-message-string condition)))))

(defun spolvero-shell--perform (buffer steps)
  "Do the command STEPS for BUFFER, without waiting.
Its message is sent when it ends.  What the plan says is said in the echo
area.  A person it asks answers in the minibuffer, to what it said last; C-g
there is (err no-person)."
  (with-current-buffer buffer
    (let ((work (sinopia-effect-perform-later
                 (spolvero-command-plan steps (lambda (message)
                                                (spolvero-shell-send buffer message)))
                 (lambda (_result)
                   (when (buffer-live-p buffer)
                     (with-current-buffer buffer
                       (setq spolvero-shell--works
                             (seq-filter #'buffer-live-p spolvero-shell--works)))))
                 (lambda (channel text)
                   (when (and (memq channel '(say tell)) (buffer-live-p buffer))
                     (with-current-buffer buffer (setq spolvero-shell--said text))
                     (message "%s" (string-trim-right text))))
                 (lambda (answer)
                   (funcall answer
                            (condition-case nil
                                (sinopia-ok (read-string
                                             (or (and (buffer-live-p buffer)
                                                      (buffer-local-value 'spolvero-shell--said
                                                                          buffer))
                                                 "")))
                              (quit (sinopia-err 'no-person))))))))
      ;; A plan that is over already has no buffer left to kill.
      (when (buffer-live-p work)
        (setq spolvero-shell--works (cons work spolvero-shell--works))))))

(defun spolvero-shell--stop ()
  "Stop the plans of this buffer that run, and listen to nothing more.
It is being killed, or started again."
  (let ((works spolvero-shell--works)
        (listening spolvero-shell--listening)
        (soon spolvero-shell--soon))
    (setq spolvero-shell--works nil
          spolvero-shell--listening nil
          spolvero-shell--refused nil
          spolvero-shell--heard nil
          spolvero-shell--soon nil)
    (when soon (cancel-timer soon))
    (seq-do (lambda (work) (when (buffer-live-p work) (kill-buffer work))) works)
    (seq-do (pcase-lambda (`(,_ . ,end)) (funcall end)) listening)))

;;;; What is listened to

(defun spolvero-shell--every (arguments hear)
  "Begin to tell HEAR the time every so many seconds, the one of ARGUMENTS.
It gives the function that ends it.  For `spolvero-shell-sources'."
  (pcase arguments
    (`(,(and seconds (pred numberp) (guard (> seconds 0))))
     (let ((timer (run-at-time seconds seconds (lambda () (funcall hear (float-time))))))
       (lambda () (cancel-timer timer))))
    (_ (error "Not a time to listen every: %S" arguments))))

(defun spolvero-shell--hook (arguments hear)
  "Begin to tell HEAR what a hook is run with: ARGUMENTS are the hook and HERE.
With HERE it is the hook of the current buffer alone.  It gives the function
that ends it.  For `spolvero-shell-sources'."
  (pcase arguments
    (`(,(and hook (pred symbolp) (guard hook)) ,here)
     (let ((buffer (current-buffer))
           (told (lambda (&rest with) (funcall hear with))))
       (add-hook hook told nil here)
       (lambda ()
         (if (not here)
             (remove-hook hook told)
           (when (buffer-live-p buffer)
             (with-current-buffer buffer (remove-hook hook told t)))))))
    (_ (error "Not a hook to listen to: %S" arguments))))

(defvar spolvero-shell-sources
  (list (cons 'every #'spolvero-shell--every)
        (cons 'hook #'spolvero-shell--hook))
  "How one begins to listen to a source, by its tag.
An alist from tags to functions.  A source is a list of its tag and what it
needs, as (every 5).  The function of a tag is called in the buffer of the
application with two arguments: what the source needs, a list, and HEAR, a
function of one argument to call with what is heard, whenever it is heard.  It
gives a function of no argument, which ends the listening.  What HEAR is given
is told soon after, not then: once for a source, with what it was given last.
Who has a source of its own adds it here.")

(defun spolvero-shell--hearing (source heard)
  "What is taken in when SOURCE said HEARD: a function from the model to a step.
What the model of then does not listen to says nothing, and one who tells badly
is said."
  (lambda (model)
    (pcase (condition-case-unless-debug condition
               (spolvero-app-hear spolvero-shell--app model source heard)
             (error (message "What %S said failed: %s" source (error-message-string condition))
                    nil))
      (`(,message) (spolvero-app-take spolvero-shell--app model message))
      (_ (spolvero-step model)))))

(defun spolvero-shell-hear (buffer source heard)
  "Bring to the application of BUFFER what SOURCE said, HEARD, now.
It is what the shell does soon after a source speaks, and the way in for who
drives an application without the world: a test has no clock to wait for."
  (spolvero-shell--enter buffer (spolvero-shell--hearing source heard)))

(defun spolvero-shell-settle (buffer)
  "Bring to the application of BUFFER, now, what its sources said and waits.
What is heard is told soon after, when Emacs has done what it is doing.  This
is for who cannot wait for that: a test, which has no turn of its own."
  (when (buffer-live-p buffer)
    (let ((soon (buffer-local-value 'spolvero-shell--soon buffer)))
      (when soon
        (cancel-timer soon)
        (spolvero-shell--tell buffer)))))

(defun spolvero-shell--tell (buffer)
  "Bring to the application of BUFFER what its sources said since the last time.
All of it in one turn: one page is written, however many spoke."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (let ((heard spolvero-shell--heard))
        (setq spolvero-shell--heard nil
              spolvero-shell--soon nil)
        (apply #'spolvero-shell--enter buffer
               (seq-map (pcase-lambda (`(,source . ,what)) (spolvero-shell--hearing source what))
                        heard))))))

(defun spolvero-shell--heard (buffer source heard)
  "Keep that SOURCE said HEARD to the application of BUFFER, to tell it soon.
What it said before, and was not yet told, is forgotten: the last holds."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (setq spolvero-shell--heard
            (append (seq-remove (lambda (one) (equal (car one) source)) spolvero-shell--heard)
                    (list (cons source heard))))
      (unless spolvero-shell--soon
        (setq spolvero-shell--soon (run-at-time 0 nil #'spolvero-shell--tell buffer))))))

(defun spolvero-shell--begin (sub)
  "Begin to listen to the source of SUB, a subscription, for this buffer.
A source no one knows, or one that cannot begin, is said, once."
  (let* ((source (nth 1 sub))
         (buffer (current-buffer))
         (begin (alist-get (car source) spolvero-shell-sources))
         (end (condition-case-unless-debug condition
                  (if begin
                      (funcall begin (cdr source)
                               (lambda (heard) (spolvero-shell--heard buffer source heard)))
                    (message "No source is called %s" (car source))
                    nil)
                (error (message "Listening to %S failed: %s" source
                                (error-message-string condition))
                       nil))))
    (if (functionp end)
        (setq spolvero-shell--listening (append spolvero-shell--listening (list (cons source end))))
      (setq spolvero-shell--refused (cons source spolvero-shell--refused)))))

(defun spolvero-shell--listen ()
  "Listen to what the model of this buffer says, and to nothing else.
The sources it has no more are ended, and the new ones begun: see
`spolvero-sub-changes'.  A model that cannot say what it listens to is said,
and what was listened to goes on."
  (pcase (condition-case-unless-debug condition
             (list (spolvero-app-subscriptions spolvero-shell--app spolvero-shell--model))
           (error (message "What to listen to failed: %s" (error-message-string condition))
                  nil))
    (`(,subs)
     (pcase-let ((`(,end ,begin)
                  (spolvero-sub-changes (append (seq-map #'car spolvero-shell--listening)
                                                spolvero-shell--refused)
                                        subs)))
       (seq-do (lambda (source)
                 (let ((ending (alist-get source spolvero-shell--listening nil nil #'equal)))
                   (when ending (funcall ending))))
               end)
       (setq spolvero-shell--listening
             (seq-remove (lambda (one) (member (car one) end)) spolvero-shell--listening)
             spolvero-shell--refused
             (seq-remove (lambda (source) (member source end)) spolvero-shell--refused))
       (seq-do #'spolvero-shell--begin begin)))))

(defun spolvero-shell-listening (buffer)
  "The sources the application of BUFFER is listening to, now."
  (seq-map #'car (buffer-local-value 'spolvero-shell--listening buffer)))

;;;; The keys

(defun spolvero-shell-key (key)
  "Send what KEY sends where the point is, in the application of this buffer.
KEY is as Emacs writes it, \"s\" or \"C-c C-c\".  It is what a person does by
pressing it; a key that sends nothing there is a `user-error'."
  (unless spolvero-shell--app (user-error "This buffer has no application"))
  (cond
   ;; A lucido has its keys on its text: it is Lucido that knows what one sends.
   ((and (null spolvero-shell--page) (lucido-shown-in-p (current-buffer)))
    (lucido-press-at (point) key))
   ((null spolvero-shell--page) (user-error "This buffer shows no page yet"))
   (t
    ;; What a key sends is said by the line the point is on: the text has to be ours.
    (unless (spolvero-shell--ours-p) (spolvero-shell--write spolvero-shell--page))
    (pcase (spolvero-page-sends spolvero-shell--page (spolvero-shell-id-at-point) key)
      (`(,message) (spolvero-shell-send (current-buffer) message))
      (_ (user-error "Here %s does nothing" key))))))

(defun spolvero-shell-press ()
  "Send what the key just pressed sends where the point is.
It is the one command the keys of an application are bound to."
  (interactive)
  ;; A click is where the pointer is, not where the point was.
  (when (mouse-event-p last-input-event) (mouse-set-point last-input-event))
  (spolvero-shell-key (key-description (this-single-command-keys))))

;;;; The mode, and opening

(defun spolvero-shell-hints (page id)
  "The keys that hold on the line ID of PAGE, as a line for a person: a string.
Each is the key, in bold, and its name.  See `spolvero-page-holds'."
  (mapconcat (pcase-lambda (`(action ,key ,name ,_))
               (format " %s %s " (propertize key 'face 'bold) name))
             (spolvero-page-holds page id)
             ""))

(define-derived-mode spolvero-shell-mode lucido-mode "Spolvero"
  "The mode of the buffers of an application written on Spolvero.
The text is the application's: it is read, and not written in.  It is made of
`lucido-mode': what the view gives is a lucido, and is shown as one."
  (setq truncate-lines t)
  (setq header-line-format
        '(:eval (and spolvero-shell--page (spolvero-shell--ours-p)
                     (spolvero-shell-hints spolvero-shell--page (spolvero-shell-id-at-point)))))
  (buffer-disable-undo)
  ;; g, in a buffer one only looks at, is `revert-buffer': here it writes the page whole.
  (setq-local revert-buffer-function
              (lambda (&rest _)
                (if spolvero-shell--page
                    (progn (setq spolvero-shell--tick nil)
                           (spolvero-shell--write spolvero-shell--page))
                  (lucido-show-again))))
  (add-hook 'kill-buffer-hook #'spolvero-shell--stop nil t))

(defun spolvero-shell-model (buffer)
  "The model of the application of BUFFER, now."
  (buffer-local-value 'spolvero-shell--model buffer))

(defun spolvero-shell-page (buffer)
  "The page written in BUFFER last: what is seen, as a value."
  (buffer-local-value 'spolvero-shell--page buffer))

(defun spolvero-shell-start (name app &optional mode)
  "Start the application APP in the buffer called NAME, and give the buffer.
The buffer is not shown: see `spolvero-open'.  If it was there, what it had is
written over, and the plans of an application that ran in it are stopped.
MODE, if given, is the mode of the buffer: one made of `spolvero-shell-mode',
with keys of its own, which are under those the page says.  A mode that is not
made of it is refused."
  (let ((buffer (get-buffer-create name)))
    (with-current-buffer buffer
      (spolvero-shell--stop)
      (funcall (or mode #'spolvero-shell-mode))
      (unless (derived-mode-p 'spolvero-shell-mode)
        (signal 'wrong-type-argument (list 'spolvero-shell-mode mode)))
      (setq spolvero-shell--app app)
      (spolvero-shell--enter buffer (lambda (_model) (spolvero-app-init app))))
    buffer))

(defun spolvero-open (name app &optional mode)
  "Open the application APP in the buffer called NAME, and show it.
It gives the buffer.  MODE is as for `spolvero-shell-start'."
  (let ((buffer (spolvero-shell-start name app mode)))
    (pop-to-buffer-same-window buffer)
    buffer))

(provide 'spolvero-shell)
;;; spolvero-shell.el ends here
