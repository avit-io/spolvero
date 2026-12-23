;;; spolvero-app-test.el --- The laws of an application, and of its shell  -*- lexical-binding: t; -*-

;;; Commentary:
;; Two applications are written here, as whoever uses Spolvero writes one: a counter, which
;; also asks the world for a number, and a list of rows, which come, go and turn.  The laws of
;; `spolvero-app' are on values.  Those of `spolvero-shell' are of the effect: they open a
;; buffer and send it messages, to see that what is in it is what the application says, and
;; that the point is where `spolvero-page-rest' says.
;;   emacs --batch -Q -L lisp -L ../sinopia/lisp -l test/spolvero-app-test.el \
;;     -f ert-run-tests-batch-and-exit

;;; Code:

(require 'ert)
(require 'seq)
(require 'subr-x)
(require 'sinopia-law)
(require 'sinopia-sum)
(require 'sinopia-effect)
(require 'sinopia-steps)
(require 'spolvero)

(defmacro spolvero-app-test--undebugged (&rest body)
  "BODY as it goes for a person who is not looking for an error.
ERT sets `debug-on-error', and then what fails is not caught: see
`spolvero-app-take'.  No `should' goes in BODY: ERT needs the variable to see one
that fails, and without it the whole run is aborted."
  (declare (indent 0))
  `(let ((debug-on-error nil)) ,@body))

(defmacro spolvero-app-test--saying (said &rest body)
  "BODY, undebugged, with what `message' says pushed on the variable SAID.
An error that gets out of BODY is pushed there too, as (signaled CONDITION): it
gives nil then, and the `should' after it says what happened."
  (declare (indent 1))
  `(cl-letf (((symbol-function 'message)
              (lambda (format &rest arguments) (push (apply #'format format arguments) ,said))))
     (spolvero-app-test--undebugged
       (condition-case condition
           (progn ,@body)
         (error (push (list 'signaled condition) ,said) nil)))))

;;;; A counter

(sinopia-defdata spolvero-app-test-count
  (more)
  (less)
  (zero)
  (fetch)
  (got result))

(defun spolvero-app-test--count-fetch ()
  "The command that asks the world for a number, and ends with what it answered."
  (sinopia-steps-use (sinopia-steps-effect #'sinopia-effect-ask '("printf" "7"))
                     (lambda (result) (sinopia-steps-done (spolvero-app-test-count-got result)))))

(defun spolvero-app-test--count-update (message n)
  "The counter N after MESSAGE: a step."
  (sinopia-case spolvero-app-test-count message
                (lambda () (spolvero-step (1+ n)))
                (lambda () (spolvero-step (1- n)))
                (lambda () (spolvero-step 0 (spolvero-order-say "zero")))
                (lambda () (spolvero-step n (spolvero-order-perform (spolvero-app-test--count-fetch))))
                (lambda (result)
                  (pcase result
                    (`(ok ,text) (spolvero-step (string-to-number text)))
                    (_ (spolvero-step n (spolvero-order-say "no number")))))))

(defun spolvero-app-test--count-view (n)
  "The page of the counter N."
  (spolvero-page
   (list (spolvero-line (spolvero-role-heading-line) nil
                        (list (spolvero-span (spolvero-tone-neutral) "Count")) nil)
         (spolvero-line (spolvero-role-row-line) '("n")
                        (list (spolvero-span (if (< n 0) (spolvero-tone-bad) (spolvero-tone-good))
                                             (format "%d" n)))
                        (list (spolvero-action "+" "more" (spolvero-app-test-count-more))
                              (spolvero-action "-" "less" (spolvero-app-test-count-less)))))
   (list (spolvero-action "0" "zero" (spolvero-app-test-count-zero))
         (spolvero-action "C-c f" "fetch" (spolvero-app-test-count-fetch)))))

(defconst spolvero-app-test--count
  (spolvero-app :init (spolvero-step 0)
                :update #'spolvero-app-test--count-update
                :view #'spolvero-app-test--count-view)
  "A counter: the application of the README, with a command.")

(defun spolvero-app-test--gen-count ()
  "A generator of messages of the counter that order no command."
  (sinopia-gen-element (list (spolvero-app-test-count-more) (spolvero-app-test-count-less)
                             (spolvero-app-test-count-zero)
                             (spolvero-app-test-count-got (sinopia-ok "12"))
                             (spolvero-app-test-count-got (sinopia-err '(exit 1 "" ""))))))

;;;; Rows

(sinopia-defdata spolvero-app-test-rows
  (put id text place)                   ; a new row at PLACE, or a new text for the row ID
  (drop id)
  (turn)                                ; the rows, the last first
  (fail)                                ; its update signals an error
  (stray))                              ; its update gives what is no step

(defun spolvero-app-test--rows-update (message rows)
  "ROWS, an alist from ids to texts, after MESSAGE: a step."
  (sinopia-case spolvero-app-test-rows message
                (lambda (id text place)
                  (spolvero-step
                   (if (assoc id rows)
                       (seq-map (lambda (row) (if (equal (car row) id) (cons id text) row)) rows)
                     (let ((place (% place (1+ (length rows)))))
                       (append (seq-take rows place) (list (cons id text)) (nthcdr place rows))))))
                (lambda (id)
                  (spolvero-step (seq-remove (lambda (row) (equal (car row) id)) rows)))
                (lambda () (spolvero-step (reverse rows)))
                (lambda () (error "The rows are %d, and this fails" (length rows)))
                (lambda () (length rows))))

(defun spolvero-app-test--rows-view (rows)
  "The page of ROWS: a heading that counts them, and a line for each."
  (spolvero-page
   (cons (spolvero-line (spolvero-role-heading-line) nil
                        (list (spolvero-span (spolvero-tone-neutral)
                                             (format "Rows (%d)" (length rows))))
                        nil)
         (seq-map (pcase-lambda (`(,id . ,text))
                    (spolvero-line (spolvero-role-row-line) (list id)
                                   (list (spolvero-span (spolvero-tone-neutral) text))
                                   (list (spolvero-action "k" "drop" (spolvero-app-test-rows-drop id)))))
                  rows))
   (list (spolvero-action "t" "turn" (spolvero-app-test-rows-turn)))))

(defconst spolvero-app-test--rows
  (spolvero-app :init (spolvero-step '(("a" . "one") ("b" . "two") ("c" . "three")))
                :update #'spolvero-app-test--rows-update
                :view #'spolvero-app-test--rows-view)
  "Rows that come, go, change and turn: what moves the point.")

(defun spolvero-app-test--gen-rows-message ()
  "A generator of messages of the rows: more that put and drop than that turn."
  (let ((id (sinopia-gen-element '("a" "b" "c" "d" "e"))))
    (sinopia-gen-one-of
     (list (sinopia-gen-map (lambda (arguments) (apply #'spolvero-app-test-rows-put arguments))
                            (sinopia-gen-tuple (list id (sinopia-gen-element '("one" "two" "" "x"))
                                                     (sinopia-gen-nat))))
           (sinopia-gen-map #'spolvero-app-test-rows-drop id)
           (sinopia-gen-map #'spolvero-app-test-rows-drop id)
           (sinopia-gen-element (list (spolvero-app-test-rows-turn)))
           (sinopia-gen-element (list (spolvero-app-test-rows-fail)
                                      (spolvero-app-test-rows-stray)))))))

(defun spolvero-app-test--fails-p (message)
  "Whether MESSAGE is one of the rows that fails."
  (and (member message (list (spolvero-app-test-rows-fail) (spolvero-app-test-rows-stray))) t))

;;;; The application: the cards

(seq-do (lambda (card) (seq-do #'sinopia-law-ert (sinopia-card-laws card)))
        (list spolvero-order spolvero-step))

(ert-deftest spolvero-step-is-a-model-and-its-orders ()
  (let ((say (spolvero-order-say "a")))
    (should (equal (spolvero-step 3) '(step 3 nil)))
    (should (equal (spolvero-step 3 say) `(step 3 (,say))))
    (should (equal (spolvero-step-model (spolvero-step 3 say)) 3))
    (should (equal (spolvero-step-orders (spolvero-step 3 say)) (list say)))
    (should (equal (should-error (spolvero-step-model '(step 3 (sing))))
                   '(wrong-type-argument spolvero-step (step 3 (sing)))))))

;;;; The application: what it does of its messages

(defconst spolvero-app-test--run-nothing
  (sinopia-law 'spolvero-app-run-of-no-message-is-where-it-starts
               "With no message an application is where it starts: at its init, or where it is said."
               (list (sinopia-gen-integer))
               (lambda (n)
                 (and (equal (spolvero-app-run spolvero-app-test--count nil)
                             (spolvero-app-init spolvero-app-test--count))
                      (equal (spolvero-app-run spolvero-app-test--count nil (spolvero-step n))
                             (spolvero-step n))))))

(sinopia-law-ert spolvero-app-test--run-nothing)

(defconst spolvero-app-test--run-in-a-row
  (sinopia-law 'spolvero-app-run-of-two-rows-is-one-after-the-other
               "Messages played again give the same: two rows of them are one after the other."
               (list (sinopia-gen-list (spolvero-app-test--gen-count))
                     (sinopia-gen-list (spolvero-app-test--gen-count)))
               (lambda (one other)
                 (equal (spolvero-app-run spolvero-app-test--count (append one other))
                        (spolvero-app-run spolvero-app-test--count other
                                          (spolvero-app-run spolvero-app-test--count one))))))

(sinopia-law-ert spolvero-app-test--run-in-a-row)

(sinopia-law-ert
 (sinopia-law 'spolvero-app-run-of-one-message-is-its-update
              "One message is the update of the application: its model, and its orders after those before."
              (list (sinopia-gen-integer) (spolvero-app-test--gen-count))
              (lambda (n message)
                (let ((before (spolvero-step n (spolvero-order-say "before")))
                      (step (spolvero-app-test--count-update message n)))
                  (equal (spolvero-app-run spolvero-app-test--count (list message) before)
                         (apply #'spolvero-step (spolvero-step-model step)
                                (cons (spolvero-order-say "before")
                                      (spolvero-step-orders step))))))))

(ert-deftest spolvero-app-run-examples ()
  (should (equal (spolvero-app-run spolvero-app-test--count
                                   (list (spolvero-app-test-count-more) (spolvero-app-test-count-more)
                                         (spolvero-app-test-count-less)))
                 (spolvero-step 1)))
  (should (equal (spolvero-app-run spolvero-app-test--count
                                   (list (spolvero-app-test-count-more) (spolvero-app-test-count-zero)))
                 (spolvero-step 0 (spolvero-order-say "zero"))))
  (should (equal (spolvero-page-text
                  (spolvero-app-page spolvero-app-test--count
                                     (spolvero-step-model
                                      (spolvero-app-run spolvero-app-test--count
                                                        (list (spolvero-app-test-count-less))))))
                 "Count\n-1")))

;;;; The application: a message that fails

(defconst spolvero-app-test--take-fails
  (sinopia-law 'spolvero-app-take-of-a-message-that-fails-leaves-the-model
               "A message whose update signals an error, or gives no step, leaves the model and says so."
               (list (sinopia-gen-list (spolvero-app-test--gen-rows-message))
                     (sinopia-gen-element (list (spolvero-app-test-rows-fail)
                                                (spolvero-app-test-rows-stray))))
               (lambda (messages failing)
                 (spolvero-app-test--undebugged
                   (let ((model (spolvero-step-model
                                 (spolvero-app-run spolvero-app-test--rows messages))))
                     (pcase (spolvero-app-take spolvero-app-test--rows model failing)
                       (`(step ,left ((say ,text)))
                        (and (equal left model)
                             (string-search (format "%S" failing) text)
                             t))))))))

(sinopia-law-ert spolvero-app-test--take-fails)

(defconst spolvero-app-test--run-goes-on
  (sinopia-law 'spolvero-app-run-goes-on-after-a-message-that-fails
               "The messages after one that fails are taken as if it had not come."
               (list (sinopia-gen-list (spolvero-app-test--gen-rows-message)))
               (lambda (messages)
                 (spolvero-app-test--undebugged
                   (equal (spolvero-step-model
                           (spolvero-app-run spolvero-app-test--rows messages))
                          (spolvero-step-model
                           (spolvero-app-run spolvero-app-test--rows
                                             (seq-remove #'spolvero-app-test--fails-p messages))))))))

(sinopia-law-ert spolvero-app-test--run-goes-on)

(ert-deftest spolvero-app-run-meets-messages-that-fail ()
  "The laws of the rows meet rows of messages with one that fails among others."
  (let ((tally (sinopia-law-tally
                spolvero-app-test--run-goes-on
                (lambda (messages)
                  (list (cond ((not (seq-some #'spolvero-app-test--fails-p messages)) 'none-fails)
                              ((seq-every-p #'spolvero-app-test--fails-p messages) 'all-fail)
                              (t 'some-fail)))))))
    (should (<= 30 (alist-get 'some-fail tally 0)))
    (should (<= 10 (alist-get 'none-fails tally 0)))))

(ert-deftest spolvero-app-take-says-what-failed-and-why ()
  "Examples: what is said has the message and the reason, as Emacs says it."
  (let ((take (lambda (model message)
                (spolvero-app-test--undebugged
                  (spolvero-app-take spolvero-app-test--rows model message)))))
    (should (equal (funcall take '(("a" . "one")) (spolvero-app-test-rows-fail))
                   (spolvero-step '(("a" . "one"))
                                  (spolvero-order-say
                                   "(fail) failed: The rows are 1, and this fails"))))
    (should (equal (funcall take nil (spolvero-app-test-rows-stray))
                   (spolvero-step nil (spolvero-order-say
                                       "(stray) failed: Wrong type argument: spolvero-step, 0"))))))

(ert-deftest spolvero-app-refuses-what-is-no-page-and-no-start ()
  "A view that gives no page, and a start that is no step, are refused as `car' refuses a number."
  (let ((app (spolvero-app :init (spolvero-step 0)
                           :update (lambda (_ n) (1+ n))
                           :view (lambda (n) (format "%d" n)))))
    (should (equal (should-error (spolvero-app-page app 0))
                   '(wrong-type-argument spolvero-page "0")))
    (should (equal (should-error (spolvero-app-run (spolvero-app :init 0 :update #'ignore
                                                                 :view #'ignore)
                                                   nil))
                   '(wrong-type-argument spolvero-step 0)))))

;;;; A command: a plan that ends with a message

(ert-deftest spolvero-command-plan-means-its-message ()
  "An example: what a command means is said without the world, as of any plan of Sinopia."
  (let* ((sent nil)
         (plan (lambda () (spolvero-command-plan (spolvero-app-test--count-fetch)
                                                 (lambda (message) (push message sent))))))
    (should (equal (sinopia-effect-denote (funcall plan)
                                          (list :commands '((("printf" "7") . (ok "7")))))
                   '("" "" 0 nil)))
    (should (equal sent (list (spolvero-app-test-count-got (sinopia-ok "7")))))
    ;; A world with no printf: the message says so, and the application decides.
    (sinopia-effect-denote (funcall plan) nil)
    (should (equal (car sent) (spolvero-app-test-count-got (sinopia-err '(no-answer ("printf" "7"))))))
    ;; The command is in the order, and the order in the step.
    (should (equal (seq-map #'car (spolvero-step-orders
                                   (spolvero-app-test--count-update (spolvero-app-test-count-fetch) 3)))
                   '(perform)))))

;;;; The shell: what is in the buffer

(defun spolvero-app-test--shown (app messages)
  "What the buffer of APP shows after MESSAGES, sent one by one: (TEXT MODEL)."
  (let ((buffer (spolvero-shell-start (generate-new-buffer-name " spolvero-app-test") app)))
    (unwind-protect
        ;; What the application says is said in the echo area: not here, a hundred times.
        (let ((inhibit-message t) (debug-on-error nil))
          (seq-do (lambda (message) (spolvero-shell-send buffer message)) messages)
          (list (with-current-buffer buffer (buffer-substring-no-properties (point-min) (point-max)))
                (spolvero-shell-model buffer)))
      (kill-buffer buffer))))

(defun spolvero-app-test--said (app messages)
  "What APP says of MESSAGES, with no buffer: (TEXT MODEL)."
  (spolvero-app-test--undebugged
    (let ((model (spolvero-step-model (spolvero-app-run app messages))))
      (list (spolvero-page-text (spolvero-app-page app model)) model))))

(defconst spolvero-app-test--shell-faithful
  (sinopia-law 'spolvero-shell-shows-what-the-application-says
               "After any messages the buffer has the text of the page of the model they give."
               (list (sinopia-gen-list (spolvero-app-test--gen-rows-message)))
               (lambda (messages)
                 (equal (spolvero-app-test--shown spolvero-app-test--rows messages)
                        (spolvero-app-test--said spolvero-app-test--rows messages)))))

(sinopia-law-ert spolvero-app-test--shell-faithful)

(sinopia-law-ert
 (sinopia-law 'spolvero-shell-shows-the-counter
              "The same of the counter: what is in the buffer is what its messages give."
              (list (sinopia-gen-list (spolvero-app-test--gen-count)))
              (lambda (messages)
                (equal (spolvero-app-test--shown spolvero-app-test--count messages)
                       (spolvero-app-test--said spolvero-app-test--count messages)))))

(sinopia-law-ert
 (sinopia-law 'spolvero-shell-writes-again-a-buffer-someone-else-changed
              "If another wrote in the buffer, the next message writes it whole, as it should be."
              (list (sinopia-gen-list (spolvero-app-test--gen-rows-message))
                    (spolvero-app-test--gen-rows-message)
                    (sinopia-gen-nat))
              (lambda (messages last place)
                (let ((buffer (spolvero-shell-start (generate-new-buffer-name " spolvero-app-test")
                                                    spolvero-app-test--rows)))
                  (unwind-protect
                      (let ((inhibit-message t) (debug-on-error nil))
                        (seq-do (lambda (message) (spolvero-shell-send buffer message)) messages)
                        (with-current-buffer buffer
                          (let ((inhibit-read-only t))
                            (goto-char (1+ (% place (1+ (buffer-size)))))
                            (insert "someone else\n")))
                        (spolvero-shell-send buffer last)
                        (equal (with-current-buffer buffer
                                 (buffer-substring-no-properties (point-min) (point-max)))
                               (car (spolvero-app-test--said spolvero-app-test--rows
                                                         (append messages (list last))))))
                    (kill-buffer buffer))))))

(ert-deftest spolvero-shell-paints-tones-roles-and-keys ()
  "An example: the tone is a face, the role one more, and the keys of a line are on its text."
  (let ((buffer (spolvero-shell-start (generate-new-buffer-name " spolvero-app-test")
                                      spolvero-app-test--count)))
    (unwind-protect
        (with-current-buffer buffer
          (should (derived-mode-p 'spolvero-shell-mode))
          (should buffer-read-only)
          (should (equal (buffer-substring-no-properties (point-min) (point-max)) "Count\n0"))
          (should (equal (get-text-property 1 'face) '(bold)))
          (should (equal (get-text-property 7 'face) '(success)))
          (should (equal (get-text-property 7 'spolvero-id) "n"))
          (should (eq (lookup-key (get-text-property 7 'keymap) (kbd "+")) 'spolvero-shell-press))
          (should (eq (lookup-key (current-local-map) (kbd "C-c f")) 'spolvero-shell-press))
          (should-not (get-text-property 1 'keymap))
          ;; The first time, the point is on the first line it can rest on.
          (should (equal (spolvero-shell-id-at-point) "n")))
      (kill-buffer buffer))))

(ert-deftest spolvero-shell-writes-again-when-the-faces-change-or-one-asks ()
  "Examples: a new face for a tone is a reason to write, as a new page is; and so is g."
  (let ((buffer (spolvero-shell-start (generate-new-buffer-name " spolvero-app-test")
                                      spolvero-app-test--count)))
    (unwind-protect
        (with-current-buffer buffer
          ;; Someone takes the faces away, and no character changes: the shell cannot see it.
          (let ((inhibit-read-only t)) (set-text-properties (point-min) (point-max) nil))
          (should (equal (get-text-property 7 'face) nil))
          (revert-buffer)
          (should (equal (get-text-property 7 'face) '(success)))
          (let ((spolvero-shell-tone-faces '((good . shadow)))
                (inhibit-message t))
            ;; The page is the same: zero again.
            (spolvero-shell-send buffer (spolvero-app-test-count-zero))
            (should (equal (get-text-property 7 'face) '(shadow))))
          (let ((inhibit-read-only t)) (erase-buffer))
          (revert-buffer)
          (should (equal (buffer-substring-no-properties (point-min) (point-max)) "Count\n0"))
          (should (equal (spolvero-shell-id-at-point) "n")))
      (kill-buffer buffer))))

;;;; The shell: the keys

(ert-deftest spolvero-shell-key-sends-what-the-page-says ()
  "Examples: a key of the line, a key of anywhere, and a key that sends nothing there."
  (let ((buffer (spolvero-shell-start (generate-new-buffer-name " spolvero-app-test")
                                      spolvero-app-test--count)))
    (unwind-protect
        (with-current-buffer buffer
          (spolvero-shell-key "+")
          (spolvero-shell-key "+")
          (spolvero-shell-key "-")
          (should (equal (spolvero-shell-model buffer) 1))
          (should (equal (buffer-substring-no-properties (point-min) (point-max)) "Count\n1"))
          (goto-char (point-min))
          (should (equal (spolvero-shell-id-at-point) nil))
          (should-error (spolvero-shell-key "+") :type 'user-error)
          (spolvero-shell-key "0")
          (should (equal (spolvero-shell-model buffer) 0)))
      (kill-buffer buffer))))

(ert-deftest spolvero-shell-keys-are-those-of-emacs ()
  "An example: a key pressed goes through the keymaps of Emacs, to the one command."
  (let ((buffer (spolvero-shell-start (generate-new-buffer-name " spolvero-app-test")
                                      spolvero-app-test--count)))
    (unwind-protect
        (save-window-excursion
          (switch-to-buffer buffer)
          (execute-kbd-macro (kbd "+ + + -"))
          (should (equal (spolvero-shell-model buffer) 2))
          (execute-kbd-macro (kbd "0 -"))
          (should (equal (spolvero-shell-model buffer) -1))
          (should (equal (get-text-property (point) 'face) '(error))))
      (kill-buffer buffer))))

;;;; The shell: the point

(defun spolvero-app-test--painted (page)
  "The lines of PAGE as the shell writes them."
  (seq-map (lambda (line)
             (spolvero-shell-paint line spolvero-shell-tone-faces spolvero-shell-role-faces))
           (spolvero-page-lines page)))

(defun spolvero-app-test--rests (buffer messages)
  "What is wrong with the point of BUFFER after one of MESSAGES; or nil.
After each the point is on the line `spolvero-page-rest' says, of the page
before and the page after, if it was on a line it can rest on; and it is at its
column, if its line is one of those the edit keeps."
  (seq-some
   (lambda (message)
     (with-current-buffer buffer
       (let* ((before (spolvero-shell-page buffer))
              (id (spolvero-shell-id-at-point))
              (line (buffer-substring (line-beginning-position) (line-end-position)))
              (column (- (point) (line-beginning-position))))
         (spolvero-shell-send buffer message)
         (let* ((after (spolvero-shell-page buffer))
                (kept (seq-map #'cdr
                               (seq-filter (lambda (step) (eq (car step) 'keep))
                                           (spolvero-lines-script
                                            (spolvero-app-test--painted before)
                                            (spolvero-app-test--painted after))))))
           (cond ((null id) nil)
                 ((not (equal (spolvero-shell-id-at-point)
                              (car (spolvero-page-rest before after id))))
                  (list 'not-where-it-rests message))
                 ((and (seq-some (lambda (other) (equal-including-properties other line)) kept)
                       (/= (- (point) (line-beginning-position)) column))
                  (list 'not-at-its-column message)))))))
   messages))

(defconst spolvero-app-test--shell-point
  (sinopia-law 'spolvero-shell-leaves-the-point-where-the-page-says
               "After each message the point is on the line where it rests, and at its column if the line stayed."
               (list (sinopia-gen-list (spolvero-app-test--gen-rows-message))
                     (sinopia-gen-nat) (sinopia-gen-nat))
               (lambda (messages row column)
                 (let ((buffer (spolvero-shell-start (generate-new-buffer-name " spolvero-app-test")
                                                     spolvero-app-test--rows)))
                   (unwind-protect
                       (progn
                         (with-current-buffer buffer
                           (goto-char (point-min))
                           (forward-line (1+ (% row 3)))
                           (forward-char (min column (- (line-end-position) (point)))))
                         (let ((inhibit-message t) (debug-on-error nil))
                           (null (spolvero-app-test--rests buffer messages))))
                     (kill-buffer buffer))))))

(sinopia-law-ert spolvero-app-test--shell-point)

(ert-deftest spolvero-shell-point-examples ()
  "A row that goes leaves the point to the next; the last, to the one before; one that turns, keeps it."
  (let ((buffer (spolvero-shell-start (generate-new-buffer-name " spolvero-app-test")
                                      spolvero-app-test--rows)))
    (unwind-protect
        (with-current-buffer buffer
          (should (equal (spolvero-shell-id-at-point) "a"))
          (forward-line 1)
          (forward-char 2)
          (spolvero-shell-key "k")       ; b goes
          (should (equal (spolvero-shell-id-at-point) "c"))
          (spolvero-shell-key "k")       ; c goes, the last
          (should (equal (spolvero-shell-id-at-point) "a"))
          ;; The last line went: the point is at the end of the one before.
          (should (equal (- (point) (line-beginning-position)) 3))
          (spolvero-shell-send buffer (spolvero-app-test-rows-put "d" "four" 0))
          (should (equal (buffer-substring-no-properties (point-min) (point-max))
                         "Rows (2)\nfour\none"))
          (should (equal (spolvero-shell-id-at-point) "a"))
          (should (equal (- (point) (line-beginning-position)) 3))
          (spolvero-shell-key "t")       ; a is the first now, and the point is on it, at its column
          (should (equal (buffer-substring-no-properties (point-min) (point-max))
                         "Rows (2)\none\nfour"))
          (should (equal (spolvero-shell-id-at-point) "a"))
          (should (equal (- (point) (line-beginning-position)) 3)))
      (kill-buffer buffer))))

(ert-deftest spolvero-shell-leaves-the-point-of-another-window-on-its-line ()
  "An example: a window that is not the selected one keeps its own point on its row."
  (let ((buffer (spolvero-shell-start (generate-new-buffer-name " spolvero-app-test")
                                      spolvero-app-test--rows)))
    (unwind-protect
        (save-window-excursion
          (switch-to-buffer buffer)
          (delete-other-windows)
          (let ((other (split-window)))
            (set-window-point other (with-current-buffer buffer
                                      (save-excursion (goto-char (point-max))
                                                      (line-beginning-position))))
            (should (equal (spolvero-shell-id-at (window-point other) buffer) "c"))
            (spolvero-shell-send buffer (spolvero-app-test-rows-turn))
            (should (equal (spolvero-shell-id-at (window-point other) buffer) "c"))
            (spolvero-shell-send buffer (spolvero-app-test-rows-drop "c"))
            (should (equal (spolvero-shell-id-at (window-point other) buffer) "b"))))
      (kill-buffer buffer))))

;;;; The shell: the orders

(defun spolvero-app-test--wait (done)
  "Let Emacs go on until DONE says so, or for five seconds."
  (let ((until (+ (float-time) 5)))
    (while (and (not (funcall done)) (< (float-time) until))
      (sleep-for 0.05))))

(ert-deftest spolvero-shell-performs-a-command-and-takes-its-message ()
  "An example, with the world: the counter asks for a number, and Emacs is free meanwhile."
  (skip-unless (executable-find "printf"))
  (let ((buffer (spolvero-shell-start (generate-new-buffer-name " spolvero-app-test")
                                      spolvero-app-test--count)))
    (unwind-protect
        (progn
          (with-current-buffer buffer (spolvero-shell-key "C-c f"))
          (spolvero-app-test--wait (lambda () (equal (spolvero-shell-model buffer) 7)))
          (should (equal (spolvero-shell-model buffer) 7))
          (should (equal (with-current-buffer buffer
                           (buffer-substring-no-properties (point-min) (point-max)))
                         "Count\n7")))
      (kill-buffer buffer))))

(ert-deftest spolvero-shell-stops-its-commands-when-its-buffer-is-killed ()
  "An example, with the world: a command that is running does not outlive the buffer."
  (skip-unless (executable-find "sleep"))
  (let* ((sleeps (sinopia-steps-use
                  (sinopia-steps-effect #'sinopia-effect-ask '("sleep" "30"))
                  (lambda (result) (sinopia-steps-done (list 'slept result)))))
         (app (spolvero-app :init (spolvero-step 0 (spolvero-order-perform sleeps))
                            :update (lambda (_ n) (spolvero-step (1+ n)))
                            :view (lambda (_) spolvero-page-empty)))
         (running (lambda () (seq-filter (lambda (process)
                                           (equal (process-command process) '("sleep" "30")))
                                         (process-list))))
         (buffer (spolvero-shell-start (generate-new-buffer-name " spolvero-app-test") app)))
    (should (= (length (funcall running)) 1))
    (kill-buffer buffer)
    (spolvero-app-test--wait (lambda () (null (funcall running))))
    (should (null (funcall running)))))

(ert-deftest spolvero-shell-takes-in-one-message-at-a-time ()
  "An example: a message that comes while a step is carried out waits for the step to end.
A command that cannot be started answers at once, inside the step that ordered
it: its message is taken in after the other orders of that step, not among them."
  (let* ((fails (sinopia-steps-use
                 (sinopia-steps-effect #'sinopia-effect-ask '("spolvero-no-such-program"))
                 (lambda (result) (sinopia-steps-done (list 'answered (car result))))))
         (app (spolvero-app
               :init (spolvero-step '(start))
               :update (lambda (message model)
                         (pcase message
                           ('(go) (spolvero-step (cons 'went model)
                                                 (spolvero-order-perform fails)
                                                 (spolvero-order-say "first")))
                           (`(answered ,how) (spolvero-step (cons how model)
                                                            (spolvero-order-say "second")))))
               :view (lambda (_) spolvero-page-empty)))
         (buffer (spolvero-shell-start (generate-new-buffer-name " spolvero-app-test") app))
         (said nil))
    (unwind-protect
        (cl-letf (((symbol-function 'message)
                   (lambda (format &rest arguments) (push (apply #'format format arguments) said))))
          (spolvero-shell-send buffer '(go))
          (should (equal (reverse said) '("first" "second")))
          (should (equal (spolvero-shell-model buffer) '(err went start))))
      (kill-buffer buffer))))

(ert-deftest spolvero-shell-asks-a-person-in-the-minibuffer ()
  "An example: a plan that asks a person is answered where Emacs asks, with what it said."
  (let* ((asks (sinopia-steps-use
                (sinopia-steps-effect #'sinopia-effect-prompt "name? ")
                (lambda (answer) (sinopia-steps-done (list 'named answer)))))
         (app (spolvero-app :init (spolvero-step nil (spolvero-order-perform asks))
                            :update (lambda (message _) (spolvero-step message))
                            :view (lambda (_) spolvero-page-empty)))
         (asked nil)
         (buffer (cl-letf (((symbol-function 'read-string)
                            (lambda (prompt &rest _) (push prompt asked) "Giotto")))
                   (let ((inhibit-message t))
                     (spolvero-shell-start (generate-new-buffer-name " spolvero-app-test") app)))))
    (unwind-protect
        (progn
          (should (equal asked '("name? ")))
          (should (equal (spolvero-shell-model buffer) '(named (ok "Giotto")))))
      (kill-buffer buffer))))

(ert-deftest spolvero-shell-goes-on-after-a-message-that-fails ()
  "An example: a message that fails is said, and those that wait behind it are taken in."
  (let ((buffer (spolvero-shell-start (generate-new-buffer-name " spolvero-app-test")
                                      spolvero-app-test--rows))
        (said nil))
    (unwind-protect
        (progn
          (spolvero-app-test--saying said
            (spolvero-shell-send buffer (spolvero-app-test-rows-fail))
            (spolvero-shell-send buffer (spolvero-app-test-rows-drop "a")))
          (should (equal said '("(fail) failed: The rows are 3, and this fails")))
          (should (equal (with-current-buffer buffer
                           (buffer-substring-no-properties (point-min) (point-max)))
                         "Rows (2)\ntwo\nthree")))
      (kill-buffer buffer))))

(ert-deftest spolvero-shell-keeps-the-page-when-the-view-fails ()
  "An example: a model that cannot be shown leaves the page of before, and it is said.
The model is the new one: a message that makes it one that can be shown shows it."
  (let* ((app (spolvero-app :init (spolvero-step 1)
                            :update (lambda (message _) (spolvero-step message))
                            :view (lambda (n)
                                    (spolvero-page
                                     (list (spolvero-line (spolvero-role-note-line) nil
                                                          (list (spolvero-span (spolvero-tone-neutral)
                                                                               (format "%d" (/ 6 n))))
                                                          nil))
                                     nil))))
         (buffer (spolvero-shell-start (generate-new-buffer-name " spolvero-app-test") app))
         (said nil)
         (text (lambda () (with-current-buffer buffer
                            (buffer-substring-no-properties (point-min) (point-max))))))
    (unwind-protect
        (progn
          (should (equal (funcall text) "6"))
          (spolvero-app-test--saying said (spolvero-shell-send buffer 0))
          (should (equal (spolvero-shell-model buffer) 0))
          (should (equal (funcall text) "6"))
          (should (equal said '("The page failed: Arithmetic error")))
          (spolvero-app-test--saying said (spolvero-shell-send buffer 3))
          (should (equal (funcall text) "2")))
      (kill-buffer buffer))))

(ert-deftest spolvero-shell-carries-out-the-orders-after-one-that-fails ()
  "An example: an order that cannot be carried out is said, and the others are carried out."
  (let* ((app (spolvero-app
               :init (spolvero-step 0
                                    (spolvero-order-perform (lambda (_) (error "No plan")))
                                    (spolvero-order-say "after"))
               :update (lambda (_ n) (spolvero-step n))
               :view (lambda (_) spolvero-page-empty)))
         (said nil)
         (buffer (spolvero-app-test--saying said
                   (spolvero-shell-start (generate-new-buffer-name " spolvero-app-test") app))))
    (unwind-protect
        (should (equal (reverse said) '("An order failed: No plan" "after")))
      (when buffer (kill-buffer buffer)))))

(ert-deftest spolvero-shell-says-a-word ()
  "An example: what an order says is said by `message'."
  (let ((buffer (spolvero-shell-start (generate-new-buffer-name " spolvero-app-test")
                                      spolvero-app-test--count))
        (said nil))
    (unwind-protect
        (cl-letf (((symbol-function 'message)
                   (lambda (format &rest arguments) (push (apply #'format format arguments) said))))
          (spolvero-shell-send buffer (spolvero-app-test-count-zero))
          (should (equal said '("zero"))))
      (kill-buffer buffer))))

;;;; The shell: a mode of one's own

(defvar spolvero-app-test--mode-did nil "What the commands of the mode of the tests did.")

(defvar-keymap spolvero-app-test-mode-map
  :doc "The keys of a mode of the tests: one of its own, and one the application has too."
  "x" (lambda () (interactive) (push 'x spolvero-app-test--mode-did))
  "+" (lambda () (interactive) (push 'plus spolvero-app-test--mode-did)))

(define-derived-mode spolvero-app-test-mode spolvero-shell-mode "Test"
  "A mode of the tests: it has keys of its own, and paints its own way."
  (setq-local spolvero-shell-paint-function
              (lambda (line tones roles)
                (propertize (spolvero-shell-paint line tones roles) 'spolvero-app-test t)))
  (setq header-line-format "mine"))

(ert-deftest spolvero-shell-starts-in-a-mode-of-one-s-own ()
  "An example: who has a mode of its own gives it, and its keys are under those of the page."
  (let ((buffer (spolvero-shell-start (generate-new-buffer-name " spolvero-app-test")
                                      spolvero-app-test--count 'spolvero-app-test-mode)))
    (unwind-protect
        (save-window-excursion
          (switch-to-buffer buffer)
          (setq spolvero-app-test--mode-did nil)
          (should (eq major-mode 'spolvero-app-test-mode))
          (should (derived-mode-p 'spolvero-shell-mode))
          ;; What the mode says after the shell is what holds.
          (should (equal header-line-format "mine"))
          (should (get-text-property 1 'spolvero-app-test))
          ;; A key of the mode alone; one of the line, which the mode has too; one of anywhere.
          (execute-kbd-macro (kbd "x + 0 x"))
          (should (equal spolvero-app-test--mode-did '(x x)))
          (should (equal (spolvero-shell-model buffer) 0))
          (execute-kbd-macro (kbd "+ +"))
          (should (equal (spolvero-shell-model buffer) 2))
          ;; Where the line has no such key, the one of the mode.
          (goto-char (point-min))
          (execute-kbd-macro (kbd "+"))
          (should (equal spolvero-app-test--mode-did '(plus x x)))
          ;; Written again, it is painted the same way.
          (should (get-text-property (1- (point-max)) 'spolvero-app-test)))
      (kill-buffer buffer))))

(ert-deftest spolvero-shell-refuses-a-mode-that-is-not-of-an-application ()
  (let ((name (generate-new-buffer-name " spolvero-app-test")))
    (unwind-protect
        (should-error (spolvero-shell-start name spolvero-app-test--count 'text-mode)
                      :type 'wrong-type-argument)
      (when (get-buffer name) (kill-buffer name)))))

(ert-deftest spolvero-open-shows-the-buffer ()
  (save-window-excursion
    (let ((buffer (spolvero-open (generate-new-buffer-name " spolvero-app-test") spolvero-app-test--count)))
      (unwind-protect
          (should (eq (window-buffer (selected-window)) buffer))
        (kill-buffer buffer)))))

(provide 'spolvero-app-test)
;;; spolvero-app-test.el ends here
