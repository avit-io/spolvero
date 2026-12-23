;;; spolvero-listen-test.el --- The laws of what an application listens to  -*- lexical-binding: t; -*-

;;; Commentary:
;; What an application listens to is a value its model gives: the laws on values say which
;; sources begin and which end from a model to the next, and what is made of what is heard.
;; Those of the shell are of the effect: they open a buffer, and see that what Emacs is asked
;; to tell is what the model says, with timers and hooks that are there for real.  At the end
;; is a list that follows a world it does not own, as the list of Ponteggio does.
;;   emacs --batch -Q -L lisp -L ../sinopia/lisp -l test/spolvero-listen-test.el \
;;     -f ert-run-tests-batch-and-exit

;;; Code:

(require 'ert)
(require 'seq)
(require 'subr-x)
(require 'sinopia-law)
(require 'sinopia-sum)
(require 'spolvero)

(defmacro spolvero-listen-test--saying (said &rest body)
  "BODY, as for one who is not debugging, with what `message' says pushed on SAID.
An error that gets out of BODY is pushed there too, as (signaled CONDITION).  No
`should' goes in BODY: ERT needs `debug-on-error' to see one that fails."
  (declare (indent 1))
  `(cl-letf (((symbol-function 'message)
              (lambda (format &rest arguments) (push (apply #'format format arguments) ,said))))
     (let ((debug-on-error nil))
       (condition-case condition
           (progn ,@body)
         (error (push (list 'signaled condition) ,said) nil)))))

(defun spolvero-listen-test--wait (done)
  "Let Emacs go on, timers and all, until DONE says so or for three seconds."
  (let ((until (+ (float-time) 3)))
    (while (and (not (funcall done)) (< (float-time) until))
      (sleep-for 0.02))))

(defun spolvero-listen-test--settle ()
  "Let Emacs do what it was told to do soon."
  (sleep-for 0.05))

;;;; An application that listens to what its model says

;; The model is a list of sources, and a count of what was heard.  A message is a list of
;; sources to listen to from now on, or what a source told.
(defun spolvero-listen-test--subs (model)
  "A subscription for each source of MODEL: what is heard is told with its source."
  (seq-map (lambda (source)
             (spolvero-sub source (lambda (heard) (list 'heard source heard))))
           (car model)))

(defconst spolvero-listen-test--ear
  (spolvero-app :init (spolvero-step '(nil 0))
                :update (lambda (message model)
                          (pcase message
                            (`(listen ,sources) (spolvero-step (list sources (nth 1 model))))
                            (`(heard . ,_) (spolvero-step (list (car model) (1+ (nth 1 model)))))))
                :view (lambda (_) spolvero-page-empty)
                :subscriptions #'spolvero-listen-test--subs)
  "An application that listens to the sources in its model, and counts what it hears.")

(defvar spolvero-listen-test-functions nil
  "A hook of the tests: someone outside tells that something changed.")

(defvar spolvero-listen-test-other-functions nil
  "Another hook of the tests.")

(defun spolvero-listen-test--gen-sources ()
  "A generator of lists of sources: times that never come, and two hooks."
  (sinopia-gen-list
   (sinopia-gen-element (list (spolvero-every 1000) (spolvero-every 2000) (spolvero-every 3000)
                              (spolvero-hook 'spolvero-listen-test-functions)
                              (spolvero-hook 'spolvero-listen-test-other-functions)))))

(defun spolvero-listen-test--gen-subs ()
  "A generator of lists of subscriptions, no two to the same source."
  (sinopia-gen-map (lambda (sources)
                     (seq-map (lambda (source) (spolvero-sub source #'identity))
                              (seq-uniq sources)))
                   (spolvero-listen-test--gen-sources)))

;;;; The cards

(seq-do #'sinopia-law-ert (sinopia-card-laws spolvero-sub))

(ert-deftest spolvero-sub-is-a-source-and-who-tells ()
  (should (equal (spolvero-every 5) '(every 5)))
  (should (equal (spolvero-hook 'window-setup-hook) '(hook window-setup-hook nil)))
  (should (equal (spolvero-hook 'window-setup-hook t) '(hook window-setup-hook t)))
  (should (equal (spolvero-sub (spolvero-every 5) #'identity) '(sub (every 5) identity)))
  (let ((takes (lambda (value) (funcall (sinopia-card-pred spolvero-sub) value))))
    (should (funcall takes (spolvero-sub (spolvero-every 0.05) #'identity)))
    ;; A source of someone else is a source: a tag, and what it needs.
    (should (funcall takes (spolvero-sub '(garzoni) #'identity)))
    (should-not (funcall takes (spolvero-sub "every" #'identity)))
    (should-not (funcall takes (spolvero-sub (spolvero-every 5) 3)))))

;;;; What an application listens to, of a model

(sinopia-law-ert
 (sinopia-law 'spolvero-app-subscriptions-are-what-the-model-says-each-source-once
              "An application listens to what its model says, to each source once: the first holds."
              (list (spolvero-listen-test--gen-sources))
              (lambda (sources)
                (let ((subs (spolvero-app-subscriptions spolvero-listen-test--ear (list sources 0))))
                  (and (equal (seq-map #'cadr subs) (seq-uniq sources))
                       (seq-every-p (lambda (sub)
                                      (equal (funcall (nth 2 sub) 'x) (list 'heard (nth 1 sub) 'x)))
                                    subs))))))

(ert-deftest spolvero-app-subscriptions-of-one-that-listens-to-nothing ()
  "An application with no subscriptions listens to nothing; what is no list of them is refused."
  (should (equal (spolvero-app-subscriptions
                  (spolvero-app :init (spolvero-step 0) :update #'ignore :view #'ignore) 0)
                 nil))
  (should (equal (should-error
                  (spolvero-app-subscriptions
                   (spolvero-app :init (spolvero-step 0) :subscriptions (lambda (_) '((every 5))))
                   0))
                 '(wrong-type-argument spolvero-subs ((every 5))))))

;;;; From a model to the next: which begin, which end

(defconst spolvero-listen-test--changes
  (sinopia-law 'spolvero-sub-changes-end-what-is-gone-and-begin-what-is-new
               "From what was listened to, to what should be: the sources gone end, the new begin."
               (list (spolvero-listen-test--gen-subs) (spolvero-listen-test--gen-subs))
               (lambda (old new)
                 (pcase-let* ((sources (lambda (subs) (seq-map #'cadr subs)))
                              (was (funcall sources old))
                              (is (funcall sources new))
                              (`(,end ,begin) (spolvero-sub-changes was new)))
                   (and (equal end (seq-remove (lambda (source) (member source is)) was))
                        (equal begin (seq-remove (lambda (sub) (member (nth 1 sub) was)) new))
                        ;; What goes on, with what ends taken and what begins added, is what should be.
                        (seq-set-equal-p (append (seq-remove (lambda (source) (member source end)) was)
                                                 (funcall sources begin))
                                         is))))))

(sinopia-law-ert spolvero-listen-test--changes)

(sinopia-law-ert
 (sinopia-law 'spolvero-sub-changes-are-none-when-nothing-changes
              "A model that listens to what the one before did begins nothing and ends nothing."
              (list (spolvero-listen-test--gen-subs))
              (lambda (subs)
                (equal (spolvero-sub-changes (seq-map #'cadr subs) subs) '(nil nil)))))

(ert-deftest spolvero-sub-changes-meet-what-matters ()
  "The law of the changes meets sources that end, that begin, that go on, and all three."
  (let ((tally (sinopia-law-tally
                spolvero-listen-test--changes
                (lambda (old new)
                  (pcase-let* ((was (seq-map #'cadr old))
                               (`(,end ,begin) (spolvero-sub-changes was new)))
                    (append (and end (list 'ends))
                            (and begin (list 'begins))
                            (and (seq-difference was end) (list 'goes-on))
                            (and end begin (seq-difference was end) (list 'all-three))))))))
    (seq-do (lambda (class) (should (<= 20 (alist-get class tally 0))))
            '(ends begins goes-on all-three))))

;;;; What is made of what is heard

(sinopia-law-ert
 (sinopia-law 'spolvero-app-hear-tells-what-a-source-it-listens-to-said
              "What a source says is a message if the model listens to it, and nothing if not."
              (list (spolvero-listen-test--gen-sources)
                    (sinopia-gen-element (list (spolvero-every 1000) (spolvero-every 7)
                                               (spolvero-hook 'spolvero-listen-test-functions)))
                    (sinopia-gen-nat))
              (lambda (sources source heard)
                (equal (spolvero-app-hear spolvero-listen-test--ear (list sources 0) source heard)
                       (and (member source sources) (list (list 'heard source heard)))))))

;;;; The shell: Emacs is asked to tell what the model says

(defun spolvero-listen-test--start (app)
  "A buffer with APP started in it."
  (spolvero-shell-start (generate-new-buffer-name " spolvero-listen-test") app))

(defconst spolvero-listen-test--shell-listens
  (sinopia-law 'spolvero-shell-listens-to-what-the-model-says
               "After any messages the shell listens to the sources of the model, and to no other.
And when its buffer is killed it listens to none: no timer is left, and no hook."
               (list (sinopia-gen-list (spolvero-listen-test--gen-sources)))
               (lambda (rounds)
                 (let ((timers (length timer-list))
                       (buffer (spolvero-listen-test--start spolvero-listen-test--ear)))
                   (and (unwind-protect
                            (seq-every-p
                             (lambda (sources)
                               (spolvero-shell-send buffer (list 'listen sources))
                               (and (seq-set-equal-p (spolvero-shell-listening buffer)
                                                     (seq-uniq sources))
                                    (= (- (length timer-list) timers)
                                       (seq-count (lambda (source) (eq (car source) 'every))
                                                  (seq-uniq sources)))
                                    (= (length spolvero-listen-test-functions)
                                       (if (member (spolvero-hook 'spolvero-listen-test-functions)
                                                   sources)
                                           1 0))))
                             rounds)
                          (kill-buffer buffer))
                        (= (length timer-list) timers)
                        (null spolvero-listen-test-functions)
                        (null spolvero-listen-test-other-functions))))))

(sinopia-law-ert spolvero-listen-test--shell-listens)

(ert-deftest spolvero-shell-hear-is-the-door-of-what-is-heard ()
  "Examples: what a source says enters as its message; a source not listened to says nothing."
  (let ((buffer (spolvero-listen-test--start spolvero-listen-test--ear)))
    (unwind-protect
        (progn
          (spolvero-shell-send buffer (list 'listen (list (spolvero-every 1000))))
          (spolvero-shell-hear buffer (spolvero-every 1000) 12.5)
          (spolvero-shell-hear buffer (spolvero-every 1000) 13.5)
          (should (equal (spolvero-shell-model buffer) (list (list (spolvero-every 1000)) 2)))
          (spolvero-shell-hear buffer (spolvero-every 7) 14.5)
          (should (equal (spolvero-shell-model buffer) (list (list (spolvero-every 1000)) 2))))
      (kill-buffer buffer))))

;;;; The shell: the time

(ert-deftest spolvero-shell-hears-the-time ()
  "An example, with the clock: every so many seconds the time is told, until the model says no more."
  (let* ((app (spolvero-app
               :init (spolvero-step nil)
               :update (lambda (message times) (spolvero-step (cons message times)))
               :view (lambda (_) spolvero-page-empty)
               ;; Three times, and then it listens no more.
               :subscriptions (lambda (times)
                                (and (< (length times) 3)
                                     (list (spolvero-sub (spolvero-every 0.02) #'identity))))))
         (before (float-time))
         (buffer (spolvero-listen-test--start app)))
    (unwind-protect
        (progn
          (spolvero-listen-test--wait (lambda () (<= 3 (length (spolvero-shell-model buffer)))))
          (sleep-for 0.2)
          (let ((times (spolvero-shell-model buffer)))
            (should (= (length times) 3))
            (should (seq-every-p #'floatp times))
            ;; The time that is told is the one of when it is told.
            (should (apply #'> (append times (list before))))
            (should (null (spolvero-shell-listening buffer)))))
      (kill-buffer buffer))))

;;;; The shell: a hook

(ert-deftest spolvero-shell-hears-a-hook-soon-and-once ()
  "An example: a hook that runs three times in a row is one message, soon, with what it ran with last."
  (let ((buffer (spolvero-listen-test--start spolvero-listen-test--ear))
        (hook (spolvero-hook 'spolvero-listen-test-functions))
        (heard nil))
    (unwind-protect
        (progn
          (spolvero-shell-send buffer (list 'listen (list hook)))
          (run-hook-with-args 'spolvero-listen-test-functions 'a 1)
          (run-hook-with-args 'spolvero-listen-test-functions 'b 2)
          (run-hook-with-args 'spolvero-listen-test-functions 'c 3)
          ;; Not inside the hook: whoever ran it has not finished.
          (should (equal (nth 1 (spolvero-shell-model buffer)) 0))
          (spolvero-listen-test--settle)
          (should (equal (nth 1 (spolvero-shell-model buffer)) 1))
          ;; What it is told with: the arguments of the last time.
          (setq heard (spolvero-app-hear spolvero-listen-test--ear (list (list hook) 0) hook '(c 3)))
          (should (equal heard (list (list 'heard hook '(c 3)))))
          (run-hook-with-args 'spolvero-listen-test-functions 'd 4)
          (spolvero-listen-test--settle)
          (should (equal (nth 1 (spolvero-shell-model buffer)) 2))
          ;; No more listened to: the hook is as it was, and what ran just before says nothing.
          (run-hook-with-args 'spolvero-listen-test-functions 'e 5)
          (spolvero-shell-send buffer '(listen nil))
          (should (null spolvero-listen-test-functions))
          (spolvero-listen-test--settle)
          (should (equal (nth 1 (spolvero-shell-model buffer)) 2)))
      (kill-buffer buffer))))

(ert-deftest spolvero-shell-settles-what-was-heard ()
  "An example: who cannot wait asks that what was heard be told now; then nothing waits."
  (let ((buffer (spolvero-listen-test--start spolvero-listen-test--ear))
        (timers (length timer-list)))
    (unwind-protect
        (progn
          (spolvero-shell-send buffer
                               (list 'listen (list (spolvero-hook 'spolvero-listen-test-functions))))
          (run-hook-with-args 'spolvero-listen-test-functions 'a)
          (run-hook-with-args 'spolvero-listen-test-functions 'b)
          (should (equal (nth 1 (spolvero-shell-model buffer)) 0))
          (spolvero-shell-settle buffer)
          (should (equal (nth 1 (spolvero-shell-model buffer)) 1))
          ;; It was told: no timer is left to tell it again.
          (should (= (length timer-list) timers))
          (spolvero-shell-settle buffer)
          (spolvero-listen-test--settle)
          (should (equal (nth 1 (spolvero-shell-model buffer)) 1)))
      (kill-buffer buffer))))

(ert-deftest spolvero-shell-hears-a-hook-of-its-buffer-alone ()
  "An example: a hook asked for the buffer of the application is heard there, and not elsewhere."
  (let* ((hook (spolvero-hook 'spolvero-listen-test-functions t))
         (buffer (spolvero-listen-test--start spolvero-listen-test--ear)))
    (unwind-protect
        (progn
          (spolvero-shell-send buffer (list 'listen (list hook)))
          (should (null (default-value 'spolvero-listen-test-functions)))
          (with-temp-buffer (run-hooks 'spolvero-listen-test-functions))
          (spolvero-listen-test--settle)
          (should (equal (nth 1 (spolvero-shell-model buffer)) 0))
          (with-current-buffer buffer (run-hooks 'spolvero-listen-test-functions))
          (spolvero-listen-test--settle)
          (should (equal (nth 1 (spolvero-shell-model buffer)) 1)))
      (kill-buffer buffer))))

;;;; The shell: a source of someone else, and what fails

(ert-deftest spolvero-shell-listens-to-a-source-of-someone-else ()
  "An example: who has a source of its own says how one begins to listen to it, and how one ends."
  (let* ((ears nil)
         (spolvero-shell-sources
          (cons (cons 'bell (lambda (arguments hear)
                              (push (cons arguments hear) ears)
                              (lambda () (setq ears nil))))
                spolvero-shell-sources))
         (buffer (spolvero-listen-test--start spolvero-listen-test--ear)))
    (unwind-protect
        (progn
          (spolvero-shell-send buffer '(listen ((bell "door"))))
          (should (equal (seq-map #'car ears) '(("door"))))
          (funcall (cdar ears) 'ring)
          (spolvero-listen-test--settle)
          (should (equal (nth 1 (spolvero-shell-model buffer)) 1))
          (spolvero-shell-send buffer '(listen nil))
          (should (null ears)))
      (kill-buffer buffer))))

(ert-deftest spolvero-shell-says-what-it-cannot-listen-to ()
  "Examples: a source no one knows, one who tells badly, a model that cannot say: said, and on."
  (let* ((said nil)
         (app (spolvero-app
               :init (spolvero-step 'well)
               :update (lambda (message _) (spolvero-step message))
               :view (lambda (_) spolvero-page-empty)
               :subscriptions
               (lambda (model)
                 (pcase model
                   ('well (list (spolvero-sub (spolvero-every 1000) (lambda (_) (error "No word")))
                                (spolvero-sub '(thunder) #'identity)))
                   ('badly (error "Nothing to listen to"))))))
         (buffer (spolvero-listen-test--saying said (spolvero-listen-test--start app))))
    (unwind-protect
        (progn
          ;; The source no one knows is said, and the other is listened to.
          (should (equal said '("No source is called thunder")))
          (should (equal (spolvero-shell-listening buffer) (list (spolvero-every 1000))))
          (spolvero-listen-test--saying said
            (spolvero-shell-hear buffer (spolvero-every 1000) 1.0))
          (should (equal (car said) "What (every 1000) said failed: No word"))
          (should (equal (spolvero-shell-model buffer) 'well))
          ;; A model that cannot say what it listens to: what was listened to goes on.
          (spolvero-listen-test--saying said (spolvero-shell-send buffer 'badly))
          (should (equal (car said) "What to listen to failed: Nothing to listen to"))
          (should (equal (spolvero-shell-listening buffer) (list (spolvero-every 1000)))))
      (kill-buffer buffer))))

;;;; The orders that are of Emacs

(ert-deftest spolvero-shell-does-and-asks-what-is-of-emacs ()
  "Examples: an order does what no plan says, another asks Emacs and sends what it answers."
  (let* ((done nil)
         (app (spolvero-app
               :init (spolvero-step '(start))
               :update (lambda (message model)
                         (pcase message
                           ;; What is done may leave Emacs in another buffer, as going to
                           ;; one does: what comes after is done in that of the application.
                           ('go (spolvero-step model
                                               (spolvero-order-do
                                                (lambda ()
                                                  (push (current-buffer) done)
                                                  (set-buffer (get-buffer-create " *elsewhere*"))))
                                               (spolvero-order-ask
                                                (lambda () (list 'name (buffer-name))))))
                           ('fall (spolvero-step model
                                                 (spolvero-order-do (lambda () (error "No way")))
                                                 (spolvero-order-say "after")))
                           (_ (spolvero-step (cons message model)))))
               :view (lambda (_) spolvero-page-empty)))
         (buffer (spolvero-listen-test--start app))
         (said nil))
    (unwind-protect
        (progn
          ;; From another buffer: what is of Emacs is done in that of the application.
          (with-temp-buffer (spolvero-shell-send buffer 'go))
          (should (equal done (list buffer)))
          (should (equal (spolvero-shell-model buffer)
                         (list (list 'name (buffer-name buffer)) 'start)))
          (spolvero-listen-test--saying said (spolvero-shell-send buffer 'fall))
          (should (equal (reverse said) '("An order failed: No way" "after"))))
      (kill-buffer buffer))))

;;;; The mouse

(ert-deftest spolvero-shell-paints-what-a-click-does ()
  "An example: a line with a key of the mouse says so under the pointer, and a click follows it."
  (let* ((line (lambda (key)
                 (spolvero-line (spolvero-role-row-line) '("a") (list (spolvero-plain "name"))
                                (list (spolvero-action key "go" '(go "a"))))))
         (app (lambda (key)
                (spolvero-app :init (spolvero-step nil)
                              :update (lambda (message _) (spolvero-step message))
                              :view (lambda (_) (spolvero-page (list (funcall line key)) nil)))))
         (buffer (spolvero-listen-test--start (funcall app "<mouse-2>")))
         (plain (spolvero-listen-test--start (funcall app "RET"))))
    (unwind-protect
        (progn
          (with-current-buffer buffer
            (should (equal (get-text-property 1 'mouse-face) 'highlight))
            (should (equal (get-text-property 1 'follow-link) t))
            (spolvero-shell-key "<mouse-2>")
            (should (equal (spolvero-shell-model buffer) '(go "a"))))
          (with-current-buffer plain
            (should (equal (get-text-property 1 'mouse-face) nil))))
      (kill-buffer buffer)
      (kill-buffer plain))))

;;;; A list that follows a world it does not own

(defvar spolvero-listen-test--world '(("anna" . "works") ("bruno" . "waits"))
  "What is known outside the application: who works, and how they are.")

(defun spolvero-listen-test--read ()
  "The message that says how the world is now."
  (list 'read spolvero-listen-test--world))

(defconst spolvero-listen-test--followers
  (spolvero-app
   ;; It begins with nothing, and asks.
   :init (spolvero-step nil (spolvero-order-ask #'spolvero-listen-test--read))
   :update (lambda (message rows)
             (pcase message
               (`(read ,world) (spolvero-step world))
               ('refresh (spolvero-step rows (spolvero-order-ask #'spolvero-listen-test--read)))))
   :view (lambda (rows)
           (spolvero-layout-page
            (spolvero-layout
             (list (spolvero-block-table
                    (list (spolvero-plain "who") (spolvero-plain "how"))
                    (seq-map (pcase-lambda (`(,who . ,how))
                               (spolvero-entry (spolvero-item who (list (spolvero-plain who)
                                                                        (spolvero-plain how))
                                                              nil)
                                               nil))
                             rows)
                    nil))
             (list (spolvero-action "g" "read again" 'refresh)))))
   ;; Whoever changes the world runs a hook: the world is read then, and the message has it.
   :subscriptions (lambda (_)
                    (list (spolvero-sub (spolvero-hook 'spolvero-listen-test-functions)
                                        (lambda (_) (spolvero-listen-test--read))))))
  "A list of who works, read from outside: it follows, as the list of Ponteggio does.")

(ert-deftest spolvero-shell-follows-a-world-it-does-not-own ()
  "An example: the list shows the world, follows it when it is told, and keeps the point."
  (let ((spolvero-listen-test--world '(("anna" . "works") ("bruno" . "waits") ("carla" . "works")))
        (buffer nil)
        (text (lambda (buffer)
                (with-current-buffer buffer
                  (buffer-substring-no-properties (point-min) (point-max))))))
    (unwind-protect
        (progn
          (setq buffer (spolvero-listen-test--start spolvero-listen-test--followers))
          (should (equal (funcall text buffer)
                         "who    how\nanna   works\nbruno  waits\ncarla  works"))
          (with-current-buffer buffer
            (forward-line 2)
            (should (equal (spolvero-shell-id-at-point) "carla")))
          ;; The world changes, twice, and tells: one page more is written, not two.
          (setq spolvero-listen-test--world '(("bruno" . "works") ("carla" . "works")))
          (run-hook-with-args 'spolvero-listen-test-functions "anna")
          (setq spolvero-listen-test--world '(("carla" . "has finished") ("dario" . "works")))
          (run-hook-with-args 'spolvero-listen-test-functions "bruno")
          (should (equal (funcall text buffer)
                         "who    how\nanna   works\nbruno  waits\ncarla  works"))
          (spolvero-listen-test--settle)
          (should (equal (funcall text buffer)
                         "who    how\ncarla  has finished\ndario  works"))
          (should (equal (with-current-buffer buffer (spolvero-shell-id-at-point)) "carla"))
          ;; And when no one tells, g asks.
          (setq spolvero-listen-test--world '(("dario" . "waits")))
          (with-current-buffer buffer (spolvero-shell-key "g"))
          (should (equal (funcall text buffer) "who    how\ndario  waits")))
      (when buffer (kill-buffer buffer)))))

(provide 'spolvero-listen-test)
;;; spolvero-listen-test.el ends here
