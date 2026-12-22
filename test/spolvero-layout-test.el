;;; spolvero-layout-test.el --- The laws of the components  -*- lexical-binding: t; -*-

;;; Commentary:
;; The laws of the layout are on values: what lines a layout gives, and where their cells
;; are.  The two examples of Scalpello (affresco/layout.bot) are here as they are there.  At
;; the end is an application made of components, a page of status with sections that open
;; and close, in a buffer: it is what the point and its order are for.
;;   emacs --batch -Q -L lisp -L ../sinopia/lisp -l test/spolvero-layout-test.el \
;;     -f ert-run-tests-batch-and-exit

;;; Code:

(require 'ert)
(require 'seq)
(require 'subr-x)
(require 'sinopia-law)
(require 'sinopia-sum)
(require 'spolvero)

;;;; What a layout should give, said again

(defun spolvero-layout-test--shown (blocks)
  "The items of BLOCKS that are shown, in order, and nil for a line with no id.
It says again, in another way, which lines a layout has."
  (seq-mapcat
   (lambda (block)
     (pcase-exhaustive block
       (`(,(or 'heading 'note) ,_) (list nil))
       (`(table ,names ,entries ,opened)
        (append (and names (list nil))
                (seq-mapcat (pcase-lambda (`(entry ,item ,details))
                              (cons item (and (equal opened (list (nth 1 item))) details)))
                            entries)))
       (`(section ,item ,open ,inside)
        (cons item (and open (spolvero-layout-test--shown inside))))))
   blocks))

(defun spolvero-layout-test--lines (layout)
  "The lines of the page of LAYOUT, as they are: two may have the same id."
  (nth 1 (spolvero-layout-page layout)))

(defun spolvero-layout-test--gen-table ()
  "A generator of (NAMES ENTRIES OPENED): a table, with an entry open more often than not.
No two entries have the same id: which one is open is said by its id."
  (sinopia-gen-map
   (pcase-lambda (`(,names ,generated ,n))
     (let ((entries (seq-uniq generated
                              (lambda (one other) (equal (nth 1 (nth 1 one)) (nth 1 (nth 1 other)))))))
       (list names entries
             (and entries (< 0 (% n 3))
                  (list (nth 1 (nth 1 (nth (% n (length entries)) entries))))))))
   (sinopia-gen-tuple (list (sinopia-card-gen spolvero-layout--cells)
                            (sinopia-gen-list (sinopia-card-gen spolvero-entry))
                            (sinopia-gen-nat)))))

;;;; The cards

(seq-do (lambda (card) (seq-do #'sinopia-law-ert (sinopia-card-laws card)))
        spolvero-layout-cards)

(ert-deftest spolvero-layout-cards-meet-every-component ()
  "The blocks that are generated are of the four kinds, and sections have sections in them."
  (let ((kinds (seq-map (lambda (seed)
                          (let ((block (sinopia-gen-run (sinopia-card-gen spolvero-block) seed 16)))
                            (if (and (eq (car block) 'section)
                                     (seq-some (lambda (inside) (eq (car inside) 'section))
                                               (nth 3 block)))
                                'section-in-section
                              (car block))))
                        (number-sequence 0 99))))
    (seq-do (lambda (kind) (should (<= 5 (seq-count (lambda (found) (eq found kind)) kinds))))
            '(heading note table section section-in-section))))

;;;; The lines of a layout

(defconst spolvero-layout-test--lines-are-lines
  (sinopia-law 'spolvero-layout-page-has-a-line-for-each-thing-shown
               "A layout has a line for each thing shown, with its id and its keys, and no other."
               (list (sinopia-card-gen spolvero-layout))
               (lambda (layout)
                 (pcase-let ((`(layout ,blocks ,anywhere) layout)
                             (`(page ,lines ,held) (spolvero-layout-page layout)))
                   (let ((shown (spolvero-layout-test--shown blocks)))
                     (and (equal held anywhere)
                          (seq-every-p (sinopia-card-pred spolvero-line) lines)
                          (equal (seq-map #'spolvero-line-id lines)
                                 (seq-map (lambda (item) (nth 1 item)) shown))
                          (equal (seq-map (lambda (line) (nth 4 line)) lines)
                                 (seq-map (lambda (item) (nth 3 item)) shown))))))))

(sinopia-law-ert spolvero-layout-test--lines-are-lines)

(sinopia-law-ert
 (sinopia-law 'spolvero-layout-section-shows-what-is-in-it-when-it-is-open
              "A closed section is its line; an open one is its line, and then what is in it."
              (list (sinopia-card-gen spolvero-item) (sinopia-card-gen spolvero-layout--blocks))
              (lambda (item inside)
                (let ((of (lambda (open)
                            (spolvero-layout-test--lines
                             (spolvero-layout (list (spolvero-block-section item open inside))
                                              nil)))))
                  (and (= (length (funcall of nil)) 1)
                       (equal (funcall of t)
                              (append (funcall of nil)
                                      (spolvero-layout-test--lines
                                       (spolvero-layout inside nil)))))))))

;;;; The geometry of a table

(defun spolvero-layout-test--in-columns-p (lines cells-of)
  "Whether LINES are in columns, their cells being what CELLS-OF gives of each.
CELLS-OF takes the place of a line and gives the spans it was made of; the
spans of the line are those, each but the last filled with spaces up to its
column and the gap, and none cut.  A column is as wide as its widest cell."
  (let* ((cells (seq-map-indexed (lambda (_ place) (funcall cells-of place)) lines))
         (width (lambda (column)
                  (apply #'max 0 (seq-map (lambda (row)
                                            (if (nth column row) (string-width (nth 2 (nth column row))) 0))
                                          cells)))))
    (seq-every-p
     #'identity
     (seq-mapn
      (lambda (line row)
        (and (= (length (nth 3 line)) (length row))
             (seq-every-p
              #'identity
              (seq-map-indexed
               (lambda (span column)
                 (pcase-let ((`(span ,tone ,text) span)
                             (`(span ,tone-was ,text-was) (nth column row)))
                   (and (equal tone tone-was)
                        (string-prefix-p text-was text)
                        (string-blank-p (substring text (length text-was)))
                        (= (string-width text)
                           (if (= column (1- (length row)))
                               (string-width text-was)
                             (+ (funcall width column) spolvero-layout-gap))))))
               (nth 3 line)))))
      lines cells))))

(defconst spolvero-layout-test--columns
  (sinopia-law 'spolvero-layout-table-is-in-columns
               "The names and the rows of a table are in columns, each as wide as its widest cell."
               (list (spolvero-layout-test--gen-table))
               (pcase-lambda (`(,names ,entries ,_))
                 (let ((rows (append (and names (list names))
                                     (seq-map (lambda (entry) (nth 2 (nth 1 entry))) entries))))
                   (spolvero-layout-test--in-columns-p
                    (spolvero-layout-test--lines
                     (spolvero-layout (list (spolvero-block-table names entries nil)) nil))
                    (lambda (place) (nth place rows)))))))

(sinopia-law-ert spolvero-layout-test--columns)

(defconst spolvero-layout-test--details
  (sinopia-law 'spolvero-layout-details-are-a-table-of-their-own
               "The details of the open entry are under it, indented, in columns of their own."
               (list (spolvero-layout-test--gen-table))
               (pcase-lambda (`(,names ,entries ,opened))
                 (or (null opened)
                     (let* ((closed (spolvero-layout-test--lines
                                     (spolvero-layout (list (spolvero-block-table names entries nil))
                                                      nil)))
                            (open (spolvero-layout-test--lines
                                   (spolvero-layout (list (spolvero-block-table names entries opened))
                                                    nil)))
                            (place (seq-position entries (car opened)
                                                 (lambda (entry id) (equal (nth 1 (nth 1 entry)) id))))
                            (before (+ place 1 (if names 1 0)))
                            (details (nth 2 (nth place entries)))
                            (under (seq-subseq open before (+ before (length details)))))
                       ;; The other lines are as with nothing open.
                       (and (equal (append (seq-take open before)
                                           (nthcdr (+ before (length details)) open))
                                   closed)
                            (seq-every-p (lambda (line)
                                           (equal (car (nth 3 line))
                                                  (spolvero-plain spolvero-layout-indent)))
                                         under)
                            (spolvero-layout-test--in-columns-p
                             (seq-map (pcase-lambda (`(laid ,role ,id ,spans ,actions))
                                        (spolvero-line role id (cdr spans) actions))
                                      under)
                             (lambda (at) (nth 2 (nth at details))))))))))

(sinopia-law-ert spolvero-layout-test--details)

(ert-deftest spolvero-layout-table-meets-tables-worth-looking-at ()
  "The laws of the table meet rows of different lengths, names or none, and an entry open."
  (let ((tally (sinopia-law-tally
                spolvero-layout-test--details
                (pcase-lambda (`(,names ,entries ,opened))
                  (let ((lengths (seq-uniq (seq-map (lambda (entry) (length (nth 2 (nth 1 entry))))
                                                    entries))))
                    (append (list (if names 'names 'no-names))
                            (and (cdr lengths) (list 'ragged))
                            (and (cdr entries) (list 'several))
                            (and opened
                                 (nth 2 (seq-find (lambda (entry) (equal (nth 1 (nth 1 entry)) (car opened)))
                                                  entries))
                                 (list 'open-with-details))))))))
    (seq-do (lambda (class) (should (<= 15 (alist-get class tally 0))))
            '(names no-names ragged several open-with-details))))

;;;; The examples of Scalpello, as they are there

(defun spolvero-layout-test--entry-of (a b c)
  "An entry of three cells A, B and C, with two details."
  (spolvero-entry (spolvero-item a (list (spolvero-plain a) (spolvero-plain b) (spolvero-plain c)) nil)
                  (list (spolvero-item (concat a "/1")
                                       (list (spolvero-plain "first") (spolvero-plain "1")) nil)
                        (spolvero-item (concat a "/2")
                                       (list (spolvero-plain "the second") (spolvero-plain "2")) nil))))

(defun spolvero-layout-test--small-table (opened)
  "The table of two entries of affresco/layout.bot, with OPENED open."
  (let ((muted (lambda (text) (spolvero-span (spolvero-tone-muted) text))))
    (spolvero-layout
     (list (spolvero-block-heading (spolvero-plain "Two entries"))
           (spolvero-block-table
            (list (funcall muted "service") (funcall muted "condition") (funcall muted "why"))
            (list (spolvero-layout-test--entry-of "api" "fine" "all good")
                  (spolvero-layout-test--entry-of "default-checkout-80@kubernetes" "suffering" "errors"))
            opened))
     nil)))

(ert-deftest spolvero-layout-columns-follow-the-widest ()
  "A long name widens its column for every row: nothing is cut, nothing runs into its neighbour."
  (should (equal (spolvero-page-text (spolvero-layout-page (spolvero-layout-test--small-table nil)))
                 (concat "Two entries\n"
                         "service                         condition  why\n"
                         "api                             fine       all good\n"
                         "default-checkout-80@kubernetes  suffering  errors"))))

(ert-deftest spolvero-layout-details-are-their-own-table ()
  "The details of the open entry are a small table of their own, indented."
  (let ((page (spolvero-layout-page (spolvero-layout-test--small-table '("api")))))
    (should (equal (spolvero-page-text page)
                   (concat "Two entries\n"
                           "service                         condition  why\n"
                           "api                             fine       all good\n"
                           "    first       1\n"
                           "    the second  2\n"
                           "default-checkout-80@kubernetes  suffering  errors")))
    (should (equal (spolvero-page-ids page)
                   '("api" "api/1" "api/2" "default-checkout-80@kubernetes")))
    (should (equal (seq-map (lambda (line) (car (nth 1 line))) (spolvero-page-lines page))
                   '(heading-line header-line row-line detail-line detail-line row-line)))))

(ert-deftest spolvero-layout-columns-are-as-wide-as-they-look ()
  "An example: a cell is as wide as Emacs shows it, not as long as its string."
  (should (equal (spolvero-page-text
                  (spolvero-layout-page
                   (spolvero-layout
                    (list (spolvero-block-table
                           nil
                           (list (spolvero-entry (spolvero-item "a" (list (spolvero-plain "日本語")
                                                                           (spolvero-plain "x"))
                                                                nil)
                                                 nil)
                                 (spolvero-entry (spolvero-item "b" (list (spolvero-plain "abcd")
                                                                           (spolvero-plain "y"))
                                                                nil)
                                                 nil))
                           nil))
                    nil)))
                 "日本語  x\nabcd    y")))

(ert-deftest spolvero-layout-page-refuses-what-is-no-layout ()
  (should (equal (should-error (spolvero-layout-page '(layout ((heading "a")) nil)))
                 '(wrong-type-argument spolvero-layout (layout ((heading "a")) nil)))))

;;;; What is open

(sinopia-law-ert
 (sinopia-law 'spolvero-layout-toggle-opens-one-at-a-time
              "Asking twice for an entry leaves what was open; asking for another opens that one."
              (list (sinopia-card-gen spolvero-layout--id) (sinopia-card-gen spolvero-layout--id))
              (lambda (one other)
                (and (equal (spolvero-layout-toggle one nil) (list one))
                     (equal (spolvero-layout-toggle one (spolvero-layout-toggle one nil)) nil)
                     (equal (spolvero-layout-toggle other (spolvero-layout-toggle one nil))
                            (and (not (equal one other)) (list other)))))))

(sinopia-law-ert
 (sinopia-law 'spolvero-layout-toggled-opens-and-closes-one-and-leaves-the-others
              "Asking for a section opens it if it was closed, closes it if open, and leaves the others."
              (list (sinopia-card-gen spolvero-layout--id)
                    (sinopia-gen-map #'seq-uniq (sinopia-gen-list (sinopia-card-gen spolvero-layout--id))))
              (lambda (id open)
                (let ((after (spolvero-layout-toggled id open)))
                  (and (not (eq (and (member id open) t) (and (member id after) t)))
                       (seq-set-equal-p (remove id after) (remove id open))
                       (seq-set-equal-p (spolvero-layout-toggled id after) open))))))

;;;; The keys that hold on a line

(defconst spolvero-layout-test--holds
  (sinopia-law 'spolvero-page-holds-what-a-key-sends
               "The keys that hold on a line are each there once, and are those that send something."
               (list (sinopia-card-gen spolvero-page) (sinopia-card-gen spolvero-page--key))
               (lambda (page key)
                 (seq-every-p
                  (lambda (id)
                    (let* ((holds (spolvero-page-holds page id))
                           (keys (seq-map (lambda (action) (nth 1 action)) holds)))
                      (and (equal keys (seq-uniq keys))
                           (seq-every-p (lambda (action)
                                          (equal (spolvero-page-sends page id (nth 1 action))
                                                 (list (nth 3 action))))
                                        holds)
                           (eq (and (member key keys) t)
                               (and (spolvero-page-sends page id key) t)))))
                  ;; On no line, and on the first two: a page is asked again each time.
                  (seq-take (cons nil (spolvero-page-ids page)) 3)))))

(sinopia-law-ert spolvero-layout-test--holds)

;;;; An application made of components: a page of status

(sinopia-defdata spolvero-layout-test-status
  (stage file)
  (unstage file)
  (fold section))

(defun spolvero-layout-test--status-update (message model)
  "The MODEL of the status, (UNSTAGED STAGED OPEN), after MESSAGE: a step."
  (pcase-let ((`(,unstaged ,staged ,open) model))
    (sinopia-case spolvero-layout-test-status message
                  (lambda (file)
                    (spolvero-step (list (remove file unstaged) (append staged (list file)) open)))
                  (lambda (file)
                    (spolvero-step (list (append unstaged (list file)) (remove file staged) open)))
                  ;; Whoever closes a section from inside it is left on its line.
                  (lambda (section)
                    (spolvero-step (list unstaged staged (spolvero-layout-toggled section open))
                                   (spolvero-order-rest section))))))

(defun spolvero-layout-test--status-view (model)
  "The page of the status MODEL: a section for what is staged and one for what is not."
  (pcase-let* ((`(,unstaged ,staged ,open) model)
               (section
                (lambda (id title files key name message)
                  (spolvero-block-section
                   (spolvero-item id
                                  (list (spolvero-plain title)
                                        (spolvero-span (spolvero-tone-muted)
                                                       (format "(%d)" (length files))))
                                  (list (spolvero-action "TAB" "fold"
                                                         (spolvero-layout-test-status-fold id))))
                   (member id open)
                   (list (spolvero-block-table
                          nil
                          (seq-map (lambda (file)
                                     (spolvero-entry
                                      ;; The id says the section: a file that changes section
                                      ;; is another line, and the point stays where it was.
                                      (spolvero-item (concat id "/" file)
                                                     (list (spolvero-plain (concat "  " file)))
                                                     (list (spolvero-action key name
                                                                            (funcall message file))
                                                           (spolvero-action
                                                            "TAB" "fold"
                                                            (spolvero-layout-test-status-fold id))))
                                      nil))
                                   files)
                          nil))))))
    (spolvero-layout-page
     (spolvero-layout
      (list (funcall section "unstaged" "Unstaged" unstaged "s" "stage"
                     #'spolvero-layout-test-status-stage)
            (funcall section "staged" "Staged" staged "u" "unstage"
                     #'spolvero-layout-test-status-unstage))
      nil))))

(defconst spolvero-layout-test--status
  (spolvero-app :init (spolvero-step '(("foo.el" "bar.el" "baz.el") ("qux.el") ("unstaged" "staged")))
                :update #'spolvero-layout-test--status-update
                :view #'spolvero-layout-test--status-view)
  "A page of status: files that go from one section to the other, and sections that close.")

(ert-deftest spolvero-layout-status-is-what-one-expects-of-it ()
  "An example, in a buffer: the point stays in place as files leave, and rests where it is told."
  (let ((buffer (spolvero-shell-start (generate-new-buffer-name " spolvero-layout-test")
                                      spolvero-layout-test--status))
        (text (lambda () (buffer-substring-no-properties (point-min) (point-max)))))
    (unwind-protect
        (with-current-buffer buffer
          (should (equal (funcall text)
                         "Unstaged  (3)\n  foo.el\n  bar.el\n  baz.el\nStaged  (1)\n  qux.el"))
          (should (equal (spolvero-shell-id-at-point) "unstaged"))
          ;; The keys that hold where the point is, for the top of the window.
          (should (equal (substring-no-properties
                          (spolvero-shell-hints (spolvero-shell-page buffer) "unstaged/bar.el"))
                         " s stage  TAB fold "))
          (forward-line 2)
          (should (equal (spolvero-shell-id-at-point) "unstaged/bar.el"))
          ;; s, s: each time the file goes, and the point is on the one after it.
          (spolvero-shell-key "s")
          (should (equal (spolvero-shell-id-at-point) "unstaged/baz.el"))
          (spolvero-shell-key "s")
          (should (equal (funcall text)
                         "Unstaged  (1)\n  foo.el\nStaged  (3)\n  qux.el\n  bar.el\n  baz.el"))
          ;; The last of its section went: the nearest after it is the line of the next.
          (should (equal (spolvero-shell-id-at-point) "staged"))
          (forward-line -1)
          (should (equal (spolvero-shell-id-at-point) "unstaged/foo.el"))
          ;; TAB from inside a section closes it.  The page would say the nearest line after,
          ;; that of the next section; the application says the line of the one that closed.
          (spolvero-shell-key "TAB")
          (should (equal (funcall text)
                         "Unstaged  (1)\nStaged  (3)\n  qux.el\n  bar.el\n  baz.el"))
          (should (equal (spolvero-shell-id-at-point) "unstaged"))
          (spolvero-shell-key "TAB")
          (should (equal (funcall text)
                         "Unstaged  (1)\n  foo.el\nStaged  (3)\n  qux.el\n  bar.el\n  baz.el"))
          (should (equal (spolvero-shell-id-at-point) "unstaged")))
      (kill-buffer buffer))))

(ert-deftest spolvero-shell-rests-where-an-order-says ()
  "An example: the order moves the point of the buffer, and not that of another window."
  (let ((buffer (spolvero-shell-start (generate-new-buffer-name " spolvero-layout-test")
                                      spolvero-layout-test--status)))
    (unwind-protect
        (save-window-excursion
          (switch-to-buffer buffer)
          (delete-other-windows)
          (let ((other (split-window)))
            (set-window-point other (with-current-buffer buffer (1- (point-max))))
            (should (equal (spolvero-shell-id-at (window-point other) buffer) "staged/qux.el"))
            (goto-char (point-min))
            (forward-line 2)
            (should (equal (spolvero-shell-id-at-point) "unstaged/bar.el"))
            ;; The top of the window has the keys that hold where the point is.  The batch
            ;; has no window to format a line for: what is asked is what the line evaluates.
            (should (equal (car header-line-format) :eval))
            (should (equal (substring-no-properties (eval (cadr header-line-format) t))
                           " s stage  TAB fold "))
            (spolvero-shell-key "TAB")
            (should (equal (substring-no-properties (eval (cadr header-line-format) t))
                           " TAB fold "))
            (should (equal (spolvero-shell-id-at-point) "unstaged"))
            (should (equal (spolvero-shell-id-at (window-point other) buffer) "staged/qux.el"))
            ;; An order for a line that is not there moves nothing.
            (spolvero-shell-send buffer (spolvero-layout-test-status-fold "no such section"))
            (should (equal (spolvero-shell-id-at-point) "unstaged"))
            (should (equal (spolvero-shell-id-at (window-point other) buffer) "staged/qux.el"))))
      (kill-buffer buffer))))

(provide 'spolvero-layout-test)
;;; spolvero-layout-test.el ends here
