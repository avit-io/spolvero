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
;; A step is the model and what is left to do, the orders.  An order is a word for whoever
;; looks, a line for the point to rest on, or a command to perform.  A command is a plan of Sinopia that ends with a message:
;; steps (`sinopia-steps') whose value is the message.  So what an application asks of the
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

(sinopia-defdata spolvero-order
  ;; STEPS are steps of Sinopia that give a message: it is sent when they end.
  (perform (steps spolvero-app--command))
  ;; A word for the echo area: it asks for no answer.
  (say (text spolvero-app--word))
  ;; The point is to rest on the line whose id is ID, once the page is written: for when the
  ;; application knows better than the page where one was looking.
  (rest (id spolvero-app--word)))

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

(cl-defstruct (spolvero-app (:constructor spolvero-app (&key init update view)) (:copier nil))
  "An application, as a value.
INIT is the step it starts with.  UPDATE takes a message and the model, and
gives the step after.  VIEW takes the model and gives its page."
  (init nil :read-only t)
  (update nil :read-only t)
  (view nil :read-only t))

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
  "The page APP shows of MODEL.
A view that gives no page is refused: (wrong-type-argument spolvero-page IT)."
  (let ((page (funcall (spolvero-app-view app) model)))
    (spolvero-page-lines page)
    page))

;;;; A command

(defun spolvero-command-plan (steps send)
  "The plan that does the command STEPS, and gives SEND the message it ends with.
It is a plan of Sinopia: `sinopia-effect-denote' says what it means in a world
of values, and `sinopia-effect-perform-later' does it.  Steps that leave before
they give a value send nothing."
  (funcall steps (lambda (message) (funcall send message) nil)))

(provide 'spolvero-app)
;;; spolvero-app.el ends here
