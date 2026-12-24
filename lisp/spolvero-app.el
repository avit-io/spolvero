;;; spolvero-app.el --- An application: a model, its messages, and how they change it  -*- lexical-binding: t; -*-

;; Package-Requires: ((emacs "30.1") (sinopia "0.1.0"))

;;; Commentary:
;; It is the Elm architecture.  An application has a model, what it knows, and messages, what
;; can happen.  It is three things: where it starts, how a message changes the model, and how
;; the model is shown.  All three are values or functions on values: an application does not
;; touch the world, and does not know there is a buffer.
;;
;;   init   : Step                      where it starts
;;   update : message, model -> Step    what a message makes of the model
;;   view   : model -> Page             what is seen of it
;;
;; And a fourth, for an application that does not only answer keys: what it listens to.
;;
;;   subscriptions : model -> list of subscriptions
;;
;; A subscription is a source, a value that says what to listen to (the time, a hook of
;; Emacs, a source of someone else), and who tells: a function from what was heard to a
;; message.  Which sources are listened to is said by the model, as the page is: nothing is
;; begun or ended by the application, and what is heard comes the one way anything comes.
;;
;; A step is the model and what is left to do, the orders.  An order is a word for whoever
;; looks, a line for the point to rest on, a command to perform, or one of the two that are of
;; Emacs: a function to call for what it does, and one to call for the message it gives.  A command is a plan of Sinopia that ends with a message:
;; steps (`sinopia-steps-use') whose value is the message.  So what an application asks of the
;; world is a value, done later by one function, and what the world answers comes back the one
;; way anything comes: as a message.
;;
;; This file touches nothing.  `spolvero-app-run' says what an application makes of a row of
;; messages, with no buffer and no world: an application is tested on values, and a row of
;; messages played again gives the same.  The one place that touches Emacs is the shell,
;; `spolvero-shell'.
;;
;; An update is code of whoever writes the application, and may fail: signal an error, or
;; give what is no step.  A message that fails leaves the model as it was and is said: it does
;; not stop the application, and the messages after it are taken as if it had not come.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'sinopia-law)
(require 'sinopia-sum)
(require 'sinopia-effect)
(require 'sinopia-steps)
(require 'spolvero-page)
(require 'lucido)

;;;; The orders, and the step

(defconst spolvero-app--command
  (sinopia-card-of 'spolvero-command #'functionp
                   (sinopia-gen-element (list #'sinopia-steps-plan #'ignore)))
  "A command: steps of Sinopia whose value is a message.
Of a function only that it is one is asked: what it gives is seen when it is
performed.")

(defconst spolvero-app--word
  (sinopia-card-of 'spolvero-word #'stringp (sinopia-gen-string))
  "A word for whoever looks: a text.")

(defconst spolvero-app--id
  (sinopia-card-of 'spolvero-id (lambda (value) (and value t))
                   (sinopia-gen-element '("a" unstaged 3 ("a" . 1))))
  "The id of a node, or of a line of a page: any value but nil, which is none.")

(sinopia-defdata spolvero-order
  ;; STEPS are steps of Sinopia that give a message: it is sent when they end.
  (perform (steps spolvero-app--command))
  ;; A word for the echo area: it asks for no answer.
  (say (text spolvero-app--word))
  ;; The point is to rest on the line whose id is ID, once the page is written: for when the
  ;; application knows better than the page where one was looking.
  (rest (id spolvero-app--id))
  ;; What is of Emacs and no plan says, as showing a buffer: FUNCTION is called with no
  ;; argument, in the buffer of the application, for what it does.
  (do (function spolvero-app--command))
  ;; What Emacs knows: FUNCTION is called the same, for the message it gives, which is sent.
  (ask (function spolvero-app--command)))

(defun spolvero-step (model &rest orders)
  "The step that leaves MODEL, with ORDERS to carry out: (step MODEL ORDERS)."
  (list 'step model orders))

(defconst spolvero-step
  (sinopia-data 'spolvero-step
                (list (list 'step 'model
                            (list 'orders
                                  (sinopia-card-of
                                   'spolvero-orders
                                   (lambda (value)
                                     (and (proper-list-p value)
                                          (seq-every-p (sinopia-card-pred spolvero-order) value)))
                                   (sinopia-gen-list (sinopia-card-gen spolvero-order))))))
                (list (lambda (model orders) (apply #'spolvero-step model orders))))
  "The card of a step: a model, any value, and a list of orders.")

(defun spolvero-step-model (step)
  "The model STEP leaves.  What is not a step is refused."
  (sinopia-case spolvero-step step (lambda (model _orders) model)))

(defun spolvero-step-orders (step)
  "The orders of STEP, in the order they are carried out.
What is not a step is refused."
  (sinopia-case spolvero-step step (lambda (_model orders) orders)))

;;;; The application

(cl-defstruct (spolvero-app
               (:constructor spolvero-app
                             (&key init update view subscriptions &aux (listens subscriptions)))
               (:copier nil))
  "An application, as a value.
INIT is the step it starts with.  UPDATE takes a message and the model, and
gives the step after.  VIEW takes the model and gives its page.  SUBSCRIPTIONS,
if given, takes the model and gives what the application listens to: see
`spolvero-app-subscriptions'."
  (init nil :read-only t)
  (update nil :read-only t)
  (view nil :read-only t)
  (listens nil :read-only t))

(defun spolvero-app-take (app model message)
  "The step of APP that MESSAGE makes of MODEL.
A message fails if its update signals an error, or gives what is no step.  Then
the step leaves MODEL as it was, and its one order says the message and why: a
message that fails is one that did not come, and it is said.
With `debug-on-error' the error is not caught: who looks for it finds it where
it happens."
  (condition-case-unless-debug condition
      (let ((step (funcall (spolvero-app-update app) message model)))
        (spolvero-step-model step)
        step)
    (error (spolvero-step model
                          (spolvero-order-say
                           (format "%S failed: %s" message (error-message-string condition)))))))

(defun spolvero-app-run (app messages &optional from)
  "The step APP is left at by MESSAGES, taken in order from the step FROM.
FROM is its init if not given.  The model is the one the last message leaves;
the orders are those of FROM and then of each message, in order.  Nothing is
carried out: it is what the application says, with no buffer and no world."
  (let ((from (or from (spolvero-app-init app))))
    (seq-reduce (lambda (step message)
                  (let ((next (spolvero-app-take app (spolvero-step-model step) message)))
                    (apply #'spolvero-step (spolvero-step-model next)
                           (append (spolvero-step-orders step) (spolvero-step-orders next)))))
                messages
                ;; Asked here, so that a start that is no step is refused with no message too.
                (apply #'spolvero-step (spolvero-step-model from) (spolvero-step-orders from)))))

(defun spolvero-app-page (app model)
  "What APP shows of MODEL: a lucido, which is what a view gives.
For now a view may give a page of before instead (`spolvero-page'): the two
are told apart by their shape.  What is neither, or is a lucido that is not well
made, is refused: (wrong-type-argument lucido IT), or of spolvero-page."
  (let ((shown (funcall (spolvero-app-view app) model)))
    (cond ((eq (car-safe shown) 'page) (spolvero-page-lines shown) shown)
          ((and (lucido-p shown) (not (eq (car shown) 'span))) shown)
          (t (signal 'wrong-type-argument (list 'lucido shown))))))

;;;; What is listened to

(defconst spolvero-app--source
  (sinopia-card-of 'spolvero-source
                   (lambda (value)
                     (and (proper-list-p value) (car value) (symbolp (car value))))
                   (sinopia-gen-element '((every 1) (every 0.5) (hook window-setup-hook nil)
                                          (hook window-setup-hook t) (bell "door"))))
  "A source: a list of its tag, a symbol, and what it needs.
Which tags there are is said where one listens: see `spolvero-shell-sources'.")

(defun spolvero-every (seconds)
  "The source that tells the time every SECONDS: (every SECONDS).
What is heard is the time, as `float-time' gives it."
  (list 'every seconds))

(defun spolvero-hook (hook &optional here)
  "The source that tells when HOOK, a symbol, has run: (hook HOOK HERE).
With HERE it is the hook of the buffer of the application alone.  What is heard
is the list of what the hook was run with, the last time: it is told soon after,
and once, however many times the hook ran in between."
  (list 'hook hook (and here t)))

(defun spolvero-sub (source tell)
  "A subscription: listen to SOURCE, and TELL what is heard: (sub SOURCE TELL).
TELL takes what was heard and gives the message.  It is called when the source
is heard, and is the place to read what Emacs knows then, so that the message
has it and the update is a function of values."
  (list 'sub source tell))

(defconst spolvero-sub
  (sinopia-data 'spolvero-sub
                (list (list 'sub (list 'source spolvero-app--source)
                            (list 'tell spolvero-app--command)))
                (list #'spolvero-sub))
  "The card of a subscription: a source, and the function that tells.")

(defun spolvero-app-subscriptions (app model)
  "What APP listens to when its model is MODEL: a list of subscriptions.
Each source is there once: of two subscriptions to the same source the first
holds.  An application that says nothing listens to nothing.  What is not a list
of subscriptions is refused: (wrong-type-argument spolvero-subs IT)."
  (let ((subs (and (spolvero-app-listens app) (funcall (spolvero-app-listens app) model))))
    (if (and (proper-list-p subs) (seq-every-p (sinopia-card-pred spolvero-sub) subs))
        (seq-uniq subs (lambda (one other) (equal (nth 1 one) (nth 1 other))))
      (signal 'wrong-type-argument (list 'spolvero-subs subs)))))

(defun spolvero-sub-changes (sources subs)
  "From the SOURCES that are listened to, to the subscriptions SUBS: (END BEGIN).
END are the sources no one of SUBS has: they are to be listened to no more.
BEGIN are those of SUBS whose source is not among SOURCES: they are to begin.
A source that is in both goes on, and who tells is who SUBS says."
  (let ((wanted (seq-map #'cadr subs)))
    (list (seq-remove (lambda (source) (member source wanted)) sources)
          (seq-remove (lambda (sub) (member (nth 1 sub) sources)) subs))))

(defun spolvero-app-hear (app model source heard)
  "The message APP makes of HEARD, which SOURCE said, when its model is MODEL.
It is a maybe: a list of the message, or nil if MODEL does not listen to
SOURCE.  What was begun under a model before may still say something: what is
made of it is said by the model of now."
  (let ((sub (seq-find (lambda (sub) (equal (nth 1 sub) source))
                       (spolvero-app-subscriptions app model))))
    (and sub (list (funcall (nth 2 sub) heard)))))

;;;; A command

(defun spolvero-command-plan (steps send)
  "The plan that does the command STEPS, and gives SEND the message it ends with.
It is a plan of Sinopia: `sinopia-effect-denote' says what it means in a world
of values, and `sinopia-effect-perform-later' does it.  Steps that leave before
they give a value send nothing."
  (funcall steps (lambda (message) (funcall send message) nil)))

(provide 'spolvero-app)
;;; spolvero-app.el ends here
