;;; spolvero-on-lucido-test.el --- An application whose view gives a lucido  -*- lexical-binding: t; -*-

;;; Commentary:
;; Run with:
;;
;;   emacs --batch -Q -L lisp -L ../sinopia/lisp -l test/spolvero-on-lucido-test.el \
;;     -f ert-run-tests-batch-and-exit
;;
;; The application is the one Spolvero has: a model, its messages, how they change it.  What
;; is new is what its view gives.  These open buffers.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'sinopia-law)
(require 'lucido)
(require 'spolvero)

(defun spolvero-on-lucido-test--update (message rows)
  "ROWS, an alist from ids to texts, after MESSAGE: a step."
  (pcase-exhaustive message
    (`(put ,id ,text)
     (spolvero-step (if (assoc id rows)
                        (seq-map (lambda (row) (if (equal (car row) id) (cons id text) row)) rows)
                      (append rows (list (cons id text))))))
    (`(drop ,id) (spolvero-step (seq-remove (lambda (row) (equal (car row) id)) rows)))
    (`(go ,id) (spolvero-step rows (spolvero-order-rest id)))
    ;; Three orders: the second is left by the person, as with C-g at a question it asks.
    (`(leave ,id) (apply #'spolvero-step (append (seq-remove (lambda (row) (equal (car row) id)) rows)
                                                 (list (cons id "left")))
                         (list (spolvero-order-say "before")
                               (spolvero-order-do (lambda () (signal 'quit nil)))
                               (spolvero-order-say "after"))))
    (`(heard ,what) (spolvero-step (append rows (list (cons "heard" (format "heard %s" what))))))))

(defun spolvero-on-lucido-test--view (rows)
  "The lucido of ROWS: a heading that counts them, and a line for each, with its key."
  (lucido-stack
   (lucido-line :class 'heading (format "Rows (%d)" (length rows)))
   (seq-map (pcase-lambda (`(,id . ,text))
              (lucido-line :id id :on (lucido-on "k" "drop" (list 'drop id)) text))
            rows)))

(defconst spolvero-on-lucido-test--rows
  (spolvero-app :init (spolvero-step '(("a" . "one") ("b" . "two") ("c" . "three")))
                :update #'spolvero-on-lucido-test--update
                :view #'spolvero-on-lucido-test--view
                :subscriptions (lambda (_rows)
                                 (list (spolvero-sub '(bell "door") (lambda (what) (list 'heard what))))))
  "An application of rows, whose view gives a lucido.")

(defun spolvero-on-lucido-test--with (app then &optional mode)
  "Call THEN in a buffer where APP runs, in MODE if given, in the selected window."
  ;; The source of these tests is a bell no one rings: what it says is brought by hand.
  (let* ((spolvero-shell-sources (cons (cons 'bell (lambda (_arguments _hear) #'ignore))
                                       spolvero-shell-sources))
         (buffer (spolvero-shell-start (generate-new-buffer-name " spolvero-on-lucido-test") app mode)))
    (unwind-protect
        (save-window-excursion
          (switch-to-buffer buffer)
          ;; ERT looks for what is left with C-g too, and then no one takes it.
          (let ((inhibit-message t) (debug-on-quit nil))
            (funcall then)))
      (kill-buffer buffer))))

(defun spolvero-on-lucido-test--text ()
  "The text of the buffer one is in, with no properties."
  (buffer-substring-no-properties (point-min) (point-max)))

(ert-deftest spolvero-on-lucido-shows-the-view ()
  "The buffer has the text of the lucido the view gives of the model, in a mode made of Lucido's."
  (spolvero-on-lucido-test--with
   spolvero-on-lucido-test--rows
   (lambda ()
     (should (equal (spolvero-on-lucido-test--text) "Rows (3)\none\ntwo\nthree\n"))
     (should (derived-mode-p 'spolvero-shell-mode))
     (should (derived-mode-p 'lucido-mode))
     (should (equal (get-text-property (point-min) 'face) '(bold)))
     ;; The top of the window is for the names of columns, and here there are none.
     (should (equal header-line-format nil)))))

(ert-deftest spolvero-on-lucido-a-key-sends-its-message ()
  "A key of a node is pressed, its message is taken in, and the view is shown again."
  (spolvero-on-lucido-test--with
   spolvero-on-lucido-test--rows
   (lambda ()
     (search-forward "tw")
     (should (eq (key-binding "k") 'lucido-press))
     (execute-kbd-macro (kbd "k"))
     (should (equal (spolvero-shell-model (current-buffer)) '(("a" . "one") ("c" . "three"))))
     (should (equal (spolvero-on-lucido-test--text) "Rows (2)\none\nthree\n"))
     ;; One's line is gone: one is on what is left nearest to it.
     (should (looking-at-p "three"))
     ;; What a person does by pressing it, said by who has no keyboard.
     (spolvero-shell-key "k")
     (should (equal (spolvero-on-lucido-test--text) "Rows (1)\none\n"))
     ;; On the heading k is no key of the page.
     (goto-char (point-min))
     (should-error (spolvero-shell-key "k") :type 'user-error))))

(ert-deftest spolvero-on-lucido-an-order-says-where-to-rest ()
  "The update says on which node one is to rest: one is on its line."
  (spolvero-on-lucido-test--with
   spolvero-on-lucido-test--rows
   (lambda ()
     (spolvero-shell-send (current-buffer) '(go "c"))
     (should (looking-at-p "three"))
     (should (equal (window-point) (point)))
     ;; A node that is not there moves nothing.
     (spolvero-shell-send (current-buffer) '(go "z"))
     (should (looking-at-p "three")))))

(ert-deftest spolvero-on-lucido-hears-and-is-written-again ()
  "What a source says is told, and g writes the page whole."
  (spolvero-on-lucido-test--with
   spolvero-on-lucido-test--rows
   (lambda ()
     (spolvero-shell-hear (current-buffer) '(bell "door") "ring")
     (should (equal (spolvero-on-lucido-test--text) "Rows (4)\none\ntwo\nthree\nheard ring\n"))
     (let ((inhibit-read-only t))
       (goto-char (point-min))
       (insert "scribble\n"))
     (revert-buffer)
     (should (equal (spolvero-on-lucido-test--text) "Rows (4)\none\ntwo\nthree\nheard ring\n")))))

(defvar-keymap spolvero-on-lucido-test-mode-map
  :doc "A key of a mode of one's own, and one that a node has too."
  "x" #'ignore
  "k" #'ignore)

(define-derived-mode spolvero-on-lucido-test-mode spolvero-shell-mode "Rows"
  "A mode of one's own, for the tests.")

(ert-deftest spolvero-on-lucido-a-mode-of-one-s-own ()
  "The keys of a mode made of the shell's are under those of the nodes."
  (spolvero-on-lucido-test--with
   spolvero-on-lucido-test--rows
   (lambda ()
     (should (derived-mode-p 'spolvero-on-lucido-test-mode))
     (should (eq (key-binding "x") 'ignore))
     (should (eq (key-binding "k") 'ignore))
     (search-forward "tw")
     (should (eq (key-binding "k") 'lucido-press))
     (should (eq (key-binding (kbd "TAB")) 'lucido-toggle)))
   #'spolvero-on-lucido-test-mode))

(ert-deftest spolvero-on-lucido-a-view-gives-a-page-or-a-lucido ()
  "What a view gives is a lucido or, for now, a page: anything else is refused."
  (let ((showing (lambda (value) (spolvero-app :init (spolvero-step nil)
                                               :update (lambda (_ model) (spolvero-step model))
                                               :view (lambda (_) value)))))
    (should (equal (spolvero-app-page (funcall showing (lucido-line "a")) nil) '(line nil "a")))
    (should (equal (spolvero-app-page (funcall showing spolvero-page-empty) nil) spolvero-page-empty))
    (should-error (spolvero-app-page (funcall showing 7) nil) :type 'wrong-type-argument)
    (should-error (spolvero-app-page (funcall showing '(stack nil "a")) nil) :type 'wrong-type-argument)
    (should-error (spolvero-app-page (funcall showing (lucido-span "a")) nil) :type 'wrong-type-argument)))

(defconst spolvero-on-lucido-test--faithful
  (sinopia-law 'spolvero-on-lucido-shows-what-the-model-says
               "After any messages the buffer has the text of the lucido of the model they leave."
               (list (sinopia-gen-list
                      (sinopia-gen-one-of
                       (list (sinopia-gen-map (lambda (arguments) (cons 'put arguments))
                                              (sinopia-gen-tuple
                                               (list (sinopia-gen-element '("a" "b" "c" "d"))
                                                     (sinopia-gen-string "ab è"))))
                             (sinopia-gen-map (lambda (id) (list 'drop id))
                                              (sinopia-gen-element '("a" "b" "c" "d")))
                             (sinopia-gen-map (lambda (id) (list 'go id))
                                              (sinopia-gen-element '("a" "c" "z")))
                             (sinopia-gen-element '((leave "e")))))))
               (lambda (messages)
                 (spolvero-on-lucido-test--with
                  spolvero-on-lucido-test--rows
                  (lambda ()
                    (seq-do (lambda (message) (spolvero-shell-send (current-buffer) message)) messages)
                    (equal (spolvero-on-lucido-test--text)
                           (lucido-text
                            (spolvero-on-lucido-test--view
                             (spolvero-step-model
                              (spolvero-app-run spolvero-on-lucido-test--rows messages))))))))))

(sinopia-law-ert spolvero-on-lucido-test--faithful)

(defvar spolvero-on-lucido-test--said nil "What was said in a test, the last first.")

(ert-deftest spolvero-on-lucido-an-order-that-is-left-leaves-the-others ()
  "An example: C-g in an order leaves that one alone; it is said, and nothing gets out."
  (spolvero-on-lucido-test--with
   spolvero-on-lucido-test--rows
   (lambda ()
     (setq spolvero-on-lucido-test--said nil)
     (should (cl-letf (((symbol-function 'message)
                        (lambda (format &rest arguments)
                          (setq spolvero-on-lucido-test--said
                                (cons (apply #'format format arguments)
                                      spolvero-on-lucido-test--said)))))
               (condition-case nil
                   (progn (spolvero-shell-send (current-buffer) '(leave "e")) t)
                 (quit nil))))
     (should (equal (reverse spolvero-on-lucido-test--said) '("before" "Quit" "after")))
     (should (equal (spolvero-on-lucido-test--text) "Rows (4)\none\ntwo\nthree\nleft\n")))))

(defun spolvero-on-lucido-test--gen-id ()
  "A generator of ids, any value of who writes the view: texts, symbols, numbers, lists."
  (sinopia-gen-one-of (list (sinopia-gen-string "ab") (sinopia-gen-nat)
                            (sinopia-gen-element '(unstaged recent :key ("a" . 1) (file "b") [1 2])))))

(sinopia-law-ert
 (sinopia-law 'spolvero-on-lucido-rests-on-any-id
              "An order rests on the line of the id it says, whatever value the id is."
              (list (sinopia-gen-list (spolvero-on-lucido-test--gen-id)) (sinopia-gen-nat))
              (lambda (ids n)
                (or (null ids)
                    (let* ((ids (seq-uniq ids))
                           (id (nth (% n (length ids)) ids)))
                      (spolvero-on-lucido-test--with
                       (spolvero-app :init (spolvero-step (seq-map (lambda (id) (cons id "a row")) ids))
                                     :update #'spolvero-on-lucido-test--update
                                     :view #'spolvero-on-lucido-test--view)
                       (lambda ()
                         (goto-char (point-min))
                         (spolvero-shell-send (current-buffer) (list 'go id))
                         (equal (lucido-ids (lucido-here)) (list id)))))))))

;;;; What goes wrong, or comes at an odd moment

(defun spolvero-on-lucido-test--numbers (view &rest more)
  "An application whose model is the number of the last message, shown by VIEW.
MORE is of the application: its subscriptions."
  (apply #'spolvero-app :init (spolvero-step 0)
         :update (lambda (message _) (if (functionp message) (spolvero-step 0 (spolvero-order-do message)
                                                                            (spolvero-order-say "after"))
                                       (spolvero-step message)))
         :view view more))

(defun spolvero-on-lucido-test--saying (what)
  "Call WHAT as for a person who looks for no error; give what was said, in order.
An error that gets out is there too: (signaled CONDITION)."
  (setq spolvero-on-lucido-test--said nil)
  (let ((debug-on-error nil))
    (cl-letf (((symbol-function 'message)
               (lambda (format &rest arguments)
                 (setq spolvero-on-lucido-test--said
                       (cons (apply #'format format arguments) spolvero-on-lucido-test--said)))))
      (condition-case condition
          (funcall what)
        (error (setq spolvero-on-lucido-test--said
                     (cons (list 'signaled condition) spolvero-on-lucido-test--said))))))
  (reverse spolvero-on-lucido-test--said))

(ert-deftest spolvero-on-lucido-a-view-that-cannot-be-painted-is-said ()
  "An example: a key badly written is known when it is painted.  It is said, and nothing stops."
  (spolvero-on-lucido-test--with
   (spolvero-on-lucido-test--numbers
    (lambda (n) (lucido-line :on (lucido-on (if (= n 1) "Enter" "RET") "go" 'go) (format "n %d" n))))
   (lambda ()
     (pcase (spolvero-on-lucido-test--saying (lambda () (spolvero-shell-send (current-buffer) 1)))
       (`(,(and (pred stringp) said)) (should (string-prefix-p "The page failed: \"Enter\"" said)))
       (said (ert-fail (list "What was said" said))))
     (should (equal (spolvero-on-lucido-test--text) "n 0\n"))
     (should (equal (spolvero-shell-model (current-buffer)) 1))
     (spolvero-shell-send (current-buffer) 2)
     (should (equal (spolvero-on-lucido-test--text) "n 2\n")))))

(ert-deftest spolvero-on-lucido-one-that-kills-its-buffer-is-over ()
  "An example: an order kills the buffer of its application.  Nothing is said, or left elsewhere."
  (let ((other (generate-new-buffer " another"))
        (buffer (spolvero-shell-start (generate-new-buffer-name " spolvero-on-lucido-test")
                                      (spolvero-on-lucido-test--numbers
                                       (lambda (n) (lucido-line (format "%d" n)))))))
    (unwind-protect
        (save-window-excursion
          (switch-to-buffer other)
          (switch-to-buffer buffer)
          (should (equal (spolvero-on-lucido-test--saying
                          (lambda () (spolvero-shell-send buffer (lambda () (kill-buffer buffer)))))
                         nil))
          (should-not (buffer-live-p buffer))
          (should-not (seq-some (lambda (buffer) (local-variable-p 'spolvero-shell--taking buffer))
                                (seq-remove (lambda (buffer)
                                              (with-current-buffer buffer
                                                (derived-mode-p 'spolvero-shell-mode)))
                                            (buffer-list)))))
      (kill-buffer other)
      (when (buffer-live-p buffer) (kill-buffer buffer)))))

(sinopia-law-ert
 (sinopia-law 'spolvero-on-lucido-what-comes-as-one-begins-to-listen-is-taken
              "What a source sends as soon as it is listened to is taken in, in order, and shown."
              (list (sinopia-gen-list (sinopia-gen-nat)))
              (lambda (numbers)
                (let ((spolvero-shell-sources
                       (cons (cons 'eager (lambda (_ _)
                                            (let ((buffer (current-buffer)))
                                              (seq-do (lambda (n) (spolvero-shell-send buffer n)) numbers))
                                            #'ignore))
                             spolvero-shell-sources)))
                  (spolvero-on-lucido-test--with
                   (spolvero-on-lucido-test--numbers
                    (lambda (n) (lucido-line (format "%d" n)))
                    :subscriptions (lambda (_) (list (spolvero-sub '(eager) #'identity))))
                   (lambda ()
                     (equal (spolvero-on-lucido-test--text)
                            (format "%d\n" (or (car (last numbers)) 0)))))))))

(provide 'spolvero-on-lucido-test)
;;; spolvero-on-lucido-test.el ends here
