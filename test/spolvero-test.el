;;; spolvero-test.el --- The laws of Spolvero, as tests  -*- lexical-binding: t; -*-

;;; Commentary:
;; The laws of the lines and of the page, made tests by `sinopia-law-ert', and a few examples
;; where an example says more.  One law is of the effect: it does the edit in a buffer, to see
;; where the point is left.
;;   emacs --batch -Q -L lisp -L ../sinopia/lisp -l ../sinopia/tools/good-parts.el \
;;     -l test/spolvero-test.el -f ert-run-tests-batch-and-exit

;;; Code:

(require 'ert)
(require 'seq)
(require 'subr-x)
(require 'sinopia-law)
(require 'sinopia-sum)
(require 'sinopia-edit)
(require 'spolvero)

(defconst spolvero-test--root
  (expand-file-name ".." (file-name-directory (or load-file-name buffer-file-name)))
  "The repository: this file is in its test/.")

;;;; Generators

(defun spolvero-test--gen-lines ()
  "A generator of lines over a few strings, so that two lists share some.
One of the strings has a face: it is not the same line as the one without."
  (sinopia-gen-list
   (sinopia-gen-element (list "a" "b" "ab" "" "è " (propertize "a" 'face 'bold)))))

(defun spolvero-test--gen-stay ()
  "A generator of (OLDS NEWS PLACE COLUMN STAYED): lines of which some stay.
OLDS are lines all different.  NEWS are those of OLDS that stay, STAYED, in
their order, with new lines among them that OLDS does not have.  The line at
PLACE in OLDS stays, and COLUMN is a column of it."
  (sinopia-gen-map
   (pcase-lambda (`(,more ,place ,column ,mask ,fresh))
     ;; Never none; and the first may be a line with nothing in it.
     (let* ((olds (seq-uniq (append more (list "0"))))
            (place (% place (length olds)))
            (stays (seq-map-indexed (lambda (_ index) (or (= index place) (nth index mask))) olds))
            (new (lambda (gap)
                   (seq-map (lambda (n) (format "+%d.%d" gap n))
                            (number-sequence 1 (% (or (nth gap fresh) 0) 3))))))
       (list olds
             (append (seq-mapcat #'identity
                                 (seq-map-indexed (lambda (line index)
                                                    (append (funcall new index)
                                                            (and (nth index stays) (list line))))
                                                  olds))
                     (funcall new (length olds)))
             place
             (% column (1+ (length (nth place olds))))
             (seq-filter #'identity
                         (seq-map-indexed (lambda (line index) (and (nth index stays) line)) olds)))))
   (sinopia-gen-tuple
    (list (sinopia-gen-list (sinopia-gen-element '("a" "b" "c" "ab" "" "è")))
          (sinopia-gen-nat)
          (sinopia-gen-nat)
          (sinopia-gen-list (sinopia-gen-element '(t nil)))
          (sinopia-gen-list (sinopia-gen-nat))))))

(defun spolvero-test--kept (script)
  "The lines SCRIPT keeps."
  (seq-map #'cdr (seq-filter (lambda (step) (eq (car step) 'keep)) script)))

;;;; The lines: the script

(defconst spolvero-test--script-of-both
  (sinopia-law 'spolvero-lines-script-is-of-both
               "The kept and the dropped are the old lines, the kept and the put the new."
               (list (spolvero-test--gen-lines) (spolvero-test--gen-lines))
               (lambda (olds news)
                 (let* ((script (spolvero-lines-script olds news))
                        (but (lambda (kind)
                               (seq-map #'cdr (seq-remove (lambda (step) (eq (car step) kind))
                                                          script)))))
                   (and (seq-every-p (lambda (step) (memq (car step) '(keep drop put))) script)
                        (equal-including-properties (funcall but 'put) olds)
                        (equal-including-properties (funcall but 'drop) news))))))

(sinopia-law-ert spolvero-test--script-of-both)

(defconst spolvero-test--script-keeps-what-stays
  (sinopia-law 'spolvero-lines-script-keeps-what-stays
               "Of lines all different, those that stay in their order are those kept."
               (list (spolvero-test--gen-stay))
               (pcase-lambda (`(,olds ,news ,_ ,_ ,stayed))
                 (equal (spolvero-test--kept (spolvero-lines-script olds news)) stayed))))

(sinopia-law-ert spolvero-test--script-keeps-what-stays)

(ert-deftest spolvero-lines-script-keeps-a-line-that-comes-twice-once-for-each ()
  "Examples: the lines are told apart by where they are, not only by what they say."
  (should (equal (spolvero-lines-script '("a" "b") '("b" "a"))
                 '((drop . "a") (keep . "b") (put . "a"))))
  (should (equal (spolvero-lines-script '("a" "a") '("a"))
                 '((keep . "a") (drop . "a"))))
  (should (equal (spolvero-lines-script '("x" "a" "b" "y") '("x" "b" "y"))
                 '((keep . "x") (drop . "a") (keep . "b") (keep . "y")))))

;;;; The lines: the edit

(defconst spolvero-test--edit-faithful
  (sinopia-law 'spolvero-lines-edit-is-faithful
               "The edit is one of Sinopia, and makes the text of the old lines that of the new."
               (list (spolvero-test--gen-lines) (spolvero-test--gen-lines))
               (lambda (olds news)
                 (let ((edit (spolvero-lines-edit olds news)))
                   (and (sinopia-edit-p edit)
                        (equal-including-properties
                         (sinopia-edit-denote edit (spolvero-lines-text olds))
                         (spolvero-lines-text news)))))))

(sinopia-law-ert spolvero-test--edit-faithful)

(sinopia-law-ert
 (sinopia-law 'spolvero-lines-edit-is-faithful-from-any-start
              "The positions of the edit are those of a text that begins where it is said."
              (list (spolvero-test--gen-lines) (spolvero-test--gen-lines) (sinopia-gen-nat))
              (lambda (olds news start)
                (equal-including-properties
                 (sinopia-edit-denote (spolvero-lines-edit olds news start)
                                      (spolvero-lines-text olds) start)
                 (spolvero-lines-text news)))))

(sinopia-law-ert
 (sinopia-law 'spolvero-lines-edit-is-faithful-when-nothing-is-looked-for
              "Past the largest table nothing in between is kept, and the edit is as right."
              (list (spolvero-test--gen-lines) (spolvero-test--gen-lines))
              (lambda (olds news)
                (let ((spolvero-lines-most 0))
                  (equal-including-properties
                   (sinopia-edit-denote (spolvero-lines-edit olds news) (spolvero-lines-text olds))
                   (spolvero-lines-text news))))))

(sinopia-law-ert
 (sinopia-law 'spolvero-lines-edit-is-none-when-the-text-is-the-same
              "The edit changes nothing if, and only if, the two texts are the same."
              (list (spolvero-test--gen-lines) (spolvero-test--gen-lines))
              (lambda (olds news)
                (eq (equal (spolvero-lines-edit olds news) sinopia-edit-none)
                    (equal-including-properties (spolvero-lines-text olds)
                                                (spolvero-lines-text news))))))

(defconst spolvero-test--edit-meets
  (sinopia-law 'spolvero-lines-edit-is-one-where-two-would-meet
               "Lines put before and after a first line with nothing in it are one replacement.
Two would begin at the same place, and which comes first would not be said."
               (list (sinopia-gen-list (sinopia-gen-element '("x" "y")))
                     (sinopia-gen-list (sinopia-gen-element '("x" "y")))
                     (sinopia-gen-list (sinopia-gen-element '("a" "b"))))
               (lambda (before after rest)
                 (let* ((olds (cons "" rest))
                        (news (append before (list "") after rest))
                        (edit (spolvero-lines-edit olds news)))
                   (and (sinopia-edit-p edit)
                        (<= (length edit) 1)
                        (equal (sinopia-edit-denote edit (spolvero-lines-text olds))
                               (spolvero-lines-text news)))))))

(sinopia-law-ert spolvero-test--edit-meets)

(defconst spolvero-test--one-put
  (sinopia-law 'spolvero-lines-edit-of-a-line-put-only-inserts-it
               "A line put among others is one insertion, of the line and its newline."
               (list (spolvero-test--gen-lines) (sinopia-gen-nat)
                     (sinopia-gen-element '("a" "b" "" "new")))
               (lambda (olds place line)
                 (or (null olds)
                     (let ((place (% place (1+ (length olds)))))
                       (pcase (spolvero-lines-edit
                               olds (append (seq-take olds place) (list line) (nthcdr place olds)))
                         (`((,beg ,end ,new))
                          (and (= beg end) (= (length new) (1+ (length line)))))))))))

(sinopia-law-ert spolvero-test--one-put)

(sinopia-law-ert
 (sinopia-law 'spolvero-lines-edit-of-a-line-dropped-only-deletes-it
              "A line dropped from among others is one deletion, of the line and its newline."
              (list (spolvero-test--gen-lines) (sinopia-gen-nat))
              (lambda (olds place)
                (or (null (cdr olds))
                    (let ((place (% place (length olds))))
                      (pcase (spolvero-lines-edit
                              olds (append (seq-take olds place) (nthcdr (1+ place) olds)))
                        (`((,beg ,end ""))
                         (= (- end beg) (1+ (length (nth place olds)))))))))))

(ert-deftest spolvero-lines-edit-examples ()
  "Lines are put after the line before them, and before the first if there is none."
  (should (equal (spolvero-lines-edit '("a" "c") '("a" "b" "c")) '((2 2 "\nb"))))
  (should (equal (spolvero-lines-edit '("a" "b" "c") '("a" "x" "c" "d")) '((3 4 "x") (6 6 "\nd"))))
  (should (equal (spolvero-lines-edit '("a" "b" "c") '("a" "c")) '((3 5 ""))))
  (should (equal (spolvero-lines-edit '("a" "b" "c") '("a" "b")) '((4 6 ""))))
  (should (equal (spolvero-lines-edit '("a") '("x" "a")) '((1 1 "x\n"))))
  (should (equal (spolvero-lines-edit '("x" "a") '("y" "a")) '((1 2 "y"))))
  (should (equal (spolvero-lines-edit '("x" "a") '("a")) '((1 3 ""))))
  (should (equal (spolvero-lines-edit nil '("a" "b")) '((1 1 "a\nb"))))
  (should (equal (spolvero-lines-edit '("a" "b") nil) '((1 4 ""))))
  ;; Two that meet are one: nothing is kept between them but a line with nothing in it.
  (should (equal (spolvero-lines-edit '("") '("x" "" "y")) '((1 1 "x\n\ny"))))
  ;; No line and one line with nothing in it are the same text: there is nothing to do.
  (should (equal (spolvero-lines-edit '("") nil) sinopia-edit-none))
  (should (equal (spolvero-lines-edit nil '("")) sinopia-edit-none)))

(ert-deftest spolvero-lines-refuse-what-is-not-lines ()
  "A line with a newline in it is two, and is refused; so is what is no list of strings."
  (seq-do (lambda (value)
            (should (equal (should-error (spolvero-lines-edit value nil))
                           (list 'wrong-type-argument 'spolvero-lines-p value)))
            (should (equal (should-error (spolvero-lines-edit nil value))
                           (list 'wrong-type-argument 'spolvero-lines-p value)))
            (should (equal (should-error (spolvero-lines-text value))
                           (list 'wrong-type-argument 'spolvero-lines-p value))))
          '(("a\nb") (a) "a" 3)))

;;;; The lines: the effect, in a buffer

(defun spolvero-test--left-out-p (news place column olds)
  "Whether the point is at the beginning of the buffer, and lines are put before it.
It is at COLUMN of the line at PLACE of OLDS, which become NEWS."
  (and (= place 0) (= column 0) (not (equal (car news) (car olds)))))

(defconst spolvero-test--point-stays
  (sinopia-law 'spolvero-lines-edit-leaves-the-point-on-its-line
               "Done in a buffer, the edit leaves the point on its line, at its column, if the line stays.
But for lines put before the first, with the point at the beginning of the buffer."
               (list (spolvero-test--gen-stay))
               (pcase-lambda (`(,olds ,news ,place ,column ,_))
                 (or (spolvero-test--left-out-p news place column olds)
                     (with-temp-buffer
                       (insert (spolvero-lines-text olds))
                       (goto-char (point-min))
                       (forward-line place)
                       (forward-char column)
                       (sinopia-edit-apply (spolvero-lines-edit olds news))
                       (and (equal (buffer-string) (spolvero-lines-text news))
                            (equal (buffer-substring (line-beginning-position) (line-end-position))
                                   (nth place olds))
                            (= (- (point) (line-beginning-position)) column)))))))

(sinopia-law-ert spolvero-test--point-stays)

(ert-deftest spolvero-lines-edit-meets-the-point-where-it-matters ()
  "The law of the point meets lines put and dropped on both sides, and little of what it leaves out."
  (let ((tally (sinopia-law-tally
                spolvero-test--point-stays
                (pcase-lambda (`(,olds ,news ,place ,column ,stayed))
                  (let ((line (nth place olds)))
                    (append
                     (list (if (spolvero-test--left-out-p news place column olds) 'left-out 'seen))
                     (and (not (equal (car news) (car olds))) (list 'changed-before))
                     (and (not (equal (car (last news)) (car (last olds)))) (list 'changed-after))
                     (and (< (length stayed) (length olds)) (list 'dropped))
                     (and (< (length stayed) (length news)) (list 'put))
                     (and (= column 0) (list 'at-the-beginning))
                     (and (= column (length line)) (list 'at-the-end))))))))
    (should (<= 80 (alist-get 'seen tally 0)))
    (seq-do (lambda (class) (should (<= 20 (alist-get class tally 0))))
            '(changed-before changed-after dropped put at-the-beginning at-the-end))))

(ert-deftest spolvero-lines-edit-leaves-the-point-before-lines-put-at-the-beginning ()
  "The case the law leaves out, as it is: Emacs keeps the point before what is inserted at it."
  (with-temp-buffer
    (insert "a\nb")
    (goto-char (point-min))
    (sinopia-edit-apply (spolvero-lines-edit '("a" "b") '("x" "a" "b")))
    (should (equal (buffer-string) "x\na\nb"))
    (should (equal (buffer-substring (line-beginning-position) (line-end-position)) "x"))))

(ert-deftest spolvero-lines-edit-leaves-the-point-where-its-line-was ()
  "Examples: the point on a line that changes or goes is left where `spolvero-page-rest' looks."
  (let ((after (lambda (olds news place column)
                 (with-temp-buffer
                   (insert (spolvero-lines-text olds))
                   (goto-char (point-min))
                   (forward-line place)
                   (forward-char column)
                   (sinopia-edit-apply (spolvero-lines-edit olds news))
                   (list (buffer-substring (line-beginning-position) (line-end-position))
                         (- (point) (line-beginning-position)))))))
    ;; A line that changes: at the beginning of the one in its place.
    (should (equal (funcall after '("a" "bb" "c") '("a" "xx" "c") 1 1) '("xx" 0)))
    ;; A line that goes: at the beginning of the one after it.
    (should (equal (funcall after '("a" "bb" "c") '("a" "c") 1 1) '("c" 0)))
    ;; The last line, which goes: at the end of the one before it.
    (should (equal (funcall after '("a" "bb" "c") '("a" "bb") 2 0) '("bb" 2)))))

(ert-deftest spolvero-lines-edit-leaves-a-marker-of-another-on-its-line ()
  "An example: what holds for the point holds for a marker, as that of another window."
  (with-temp-buffer
    (insert "a\nb\nc")
    (let ((marker (copy-marker 5)))     ; the beginning of c
      (goto-char 3)                     ; the beginning of b
      (sinopia-edit-apply (spolvero-lines-edit '("a" "b" "c") '("a" "x" "b" "y" "c" "z")))
      (should (equal (buffer-string) "a\nx\nb\ny\nc\nz"))
      (should (equal (char-after (point)) ?b))
      (should (equal (char-after marker) ?c)))))

;;;; The page: the cards

(seq-do (lambda (card) (seq-do #'sinopia-law-ert (sinopia-card-laws card)))
        spolvero-page-cards)

(ert-deftest spolvero-page-cards-refuse-what-is-not-of-them ()
  "Examples: a newline in a span, a key Emacs does not read, two lines with one id."
  (let ((line (lambda (id) (spolvero-line (spolvero-role-row-line) (list id) nil nil)))
        (takes (lambda (card value) (funcall (sinopia-card-pred card) value))))
    (should (funcall takes spolvero-span (spolvero-span (spolvero-tone-good) "a")))
    (should-not (funcall takes spolvero-span (spolvero-span (spolvero-tone-good) "a\nb")))
    (should-not (funcall takes spolvero-span (spolvero-span '(loud) "a")))
    (should (funcall takes spolvero-action (spolvero-action "C-c C-c" "commit" '(commit))))
    (should-not (funcall takes spolvero-action (spolvero-action "C-c-" "commit" '(commit))))
    (should (funcall takes spolvero-page
                     (spolvero-page (list (funcall line "a") (funcall line "b")) nil)))
    (should-not (funcall takes spolvero-page
                         (spolvero-page (list (funcall line "a") (funcall line "a")) nil)))
    (should (equal (should-error (spolvero-page-lines '(page 3 nil)))
                   '(wrong-type-argument spolvero-page (page 3 nil))))
    (should (funcall takes spolvero-page spolvero-page-empty))
    (should (equal (spolvero-page-text spolvero-page-empty) ""))))

;;;; The page: what is seen

(defun spolvero-test--gen-page ()
  "A generator of pages."
  (sinopia-card-gen spolvero-page))

(defun spolvero-test--gen-pages ()
  "A generator of (OLD NEW): two pages, and NEW has some of the lines of OLD.
They are in the order they have in OLD, after some lines of its own and before
the others; a line of its own that has the id of one before it loses the id."
  (sinopia-gen-map
   (pcase-lambda (`(,old ,other ,mask ,before))
     (let* ((own (spolvero-page-lines other))
            (before (% before (1+ (length own))))
            (stay (seq-filter #'identity
                              (seq-map-indexed (lambda (line index) (and (nth index mask) line))
                                               (spolvero-page-lines old)))))
       (list old
             (spolvero-page (spolvero-page--told-apart
                             (append (seq-take own before) stay (nthcdr before own)))
                            (spolvero-page-anywhere other)))))
   (sinopia-gen-tuple (list (spolvero-test--gen-page) (spolvero-test--gen-page)
                            (sinopia-gen-list (sinopia-gen-element '(t t nil)))
                            (sinopia-gen-nat)))))

(defun spolvero-test--painted (line)
  "LINE as a shell would write it: its text, with its id and its role on it."
  (propertize (spolvero-line-text line)
              'spolvero-id (spolvero-line-id line)
              'face (and (equal (nth 1 line) (spolvero-role-heading-line)) 'bold)))

(sinopia-law-ert
 (sinopia-law 'spolvero-page-text-is-its-lines
              "The text of a page is the texts of its lines, one under the other."
              (list (spolvero-test--gen-page))
              (lambda (page)
                (let ((lines (spolvero-page-lines page)))
                  (equal (spolvero-page-text page)
                         (string-join (seq-map #'spolvero-line-text lines) "\n"))))))

(defconst spolvero-test--page-edit-faithful
  (sinopia-law 'spolvero-page-edit-is-faithful
               "The edit from a page to another makes the text of the first that of the second."
               (list (spolvero-test--gen-pages))
               (pcase-lambda (`(,old ,new))
                 (and (funcall (sinopia-card-pred spolvero-page) new)
                      (equal (sinopia-edit-denote (spolvero-page-edit old new)
                                                  (spolvero-page-text old))
                             (spolvero-page-text new))))))

(sinopia-law-ert spolvero-test--page-edit-faithful)

(sinopia-law-ert
 (sinopia-law 'spolvero-page-edit-is-faithful-as-it-is-painted
              "With one who paints, the edit makes what was painted of a page what is of the other."
              (list (spolvero-test--gen-pages))
              (pcase-lambda (`(,old ,new))
                (let ((painted (lambda (page)
                                 (spolvero-lines-text
                                  (seq-map #'spolvero-test--painted (spolvero-page-lines page))))))
                  (equal-including-properties
                   (sinopia-edit-denote (spolvero-page-edit old new #'spolvero-test--painted)
                                        (funcall painted old))
                   (funcall painted new))))))

(ert-deftest spolvero-page-edit-meets-pages-that-share-lines ()
  "The law of the edit meets pages with lines in common, and pages with none."
  (let ((tally (sinopia-law-tally
                spolvero-test--page-edit-faithful
                (pcase-lambda (`(,old ,new))
                  (let ((kept (spolvero-test--kept
                               (spolvero-lines-script
                                (seq-map #'spolvero-line-text (spolvero-page-lines old))
                                (seq-map #'spolvero-line-text (spolvero-page-lines new))))))
                    (list (if kept 'shares 'shares-nothing)))))))
    (should (<= 20 (alist-get 'shares tally 0)))
    (should (<= 10 (alist-get 'shares-nothing tally 0)))))

;;;; The page: what a key sends

(sinopia-law-ert
 (sinopia-law 'spolvero-page-sends-what-the-line-says-first
              "A key of a line sends the message of the first action of the line with that key."
              (list (spolvero-test--gen-page))
              (lambda (page)
                (seq-every-p
                 (lambda (line)
                   (or (null (spolvero-line-id line))
                       (seq-every-p
                        (lambda (action)
                          (let ((first (seq-find (lambda (other) (equal (nth 1 other) (nth 1 action)))
                                                 (nth 4 line))))
                            (equal (spolvero-page-sends page (spolvero-line-id line) (nth 1 action))
                                   (list (nth 3 first)))))
                        (nth 4 line))))
                 (spolvero-page-lines page)))))

(sinopia-law-ert
 (sinopia-law 'spolvero-page-sends-what-anywhere-says-where-the-line-says-nothing
              "On no line, and on a line without that key, a key sends what it sends anywhere."
              (list (spolvero-test--gen-page) (sinopia-card-gen spolvero-page--key))
              (lambda (page key)
                (let* ((of (lambda (actions)
                             (let ((action (seq-find (lambda (action) (equal (nth 1 action) key))
                                                     actions)))
                               (and action (list (nth 3 action))))))
                       (anywhere (funcall of (spolvero-page-anywhere page))))
                  (and (equal (spolvero-page-sends page nil key) anywhere)
                       (equal (spolvero-page-sends page "no such line" key) anywhere)
                       (seq-every-p
                        (lambda (line)
                          (or (null (spolvero-line-id line))
                              (funcall of (nth 4 line))
                              (equal (spolvero-page-sends page (spolvero-line-id line) key)
                                     anywhere)))
                        (spolvero-page-lines page)))))))

(ert-deftest spolvero-page-sends-examples ()
  (let* ((stage (spolvero-action "s" "stage" '(stage "bar.el")))
         (refresh (spolvero-action "g" "refresh" '(refresh)))
         (everything (spolvero-action "s" "stage all" '(stage-all)))
         (page (spolvero-page
                (list (spolvero-line (spolvero-role-heading-line) nil nil nil)
                      (spolvero-line (spolvero-role-row-line) '("bar.el") nil (list stage))
                      (spolvero-line (spolvero-role-row-line) '("baz.el") nil nil))
                (list refresh everything))))
    (should (equal (spolvero-page-sends page "bar.el" "s") '((stage "bar.el"))))
    (should (equal (spolvero-page-sends page "baz.el" "s") '((stage-all))))
    (should (equal (spolvero-page-sends page "bar.el" "g") '((refresh))))
    (should (equal (spolvero-page-sends page nil "s") '((stage-all))))
    (should (equal (spolvero-page-sends page "bar.el" "x") nil))))

;;;; The page: where the point rests

(defun spolvero-test--gen-rows ()
  "A generator of (OLD NEW): two pages of rows alone, each row with its id.
Some rows of OLD stay in NEW, in their order, and NEW may have rows of its own.
The rows called d, e and f are details, of the row above them."
  (let ((rows (lambda (ids)
                (spolvero-page
                 (seq-map (lambda (id)
                            (spolvero-line (if (member id '("d" "e" "f"))
                                               (spolvero-role-detail-line)
                                             (spolvero-role-row-line))
                                           (list id) nil nil))
                          ids)
                 nil))))
    (sinopia-gen-map
     (pcase-lambda (`(,ids ,mask ,more))
       ;; Three rows at the least: of one alone, none is after it and none before.  And a row
       ;; first with a detail of its own, so that there is one that has a row above it.
       (let ((olds (seq-uniq (append '("a" "d") ids '("b" "c")))))
         (list (funcall rows olds)
               (funcall rows (append (seq-filter #'identity
                                                 (seq-map-indexed
                                                  ;; Past the mask, every other row stays.
                                                  (lambda (id index)
                                                    (and (if (< index (length mask))
                                                             (nth index mask)
                                                           (= (% index 2) 0))
                                                         id))
                                                  olds))
                                     more)))))
     (sinopia-gen-tuple
      (list (sinopia-gen-list (sinopia-gen-element '("a" "b" "c" "d" "e" "f")))
            (sinopia-gen-list (sinopia-gen-element '(t nil)))
            (sinopia-gen-element '(nil nil ("x") ("x" "y"))))))))

(defun spolvero-test--gen-resting ()
  "A generator of (OLD NEW ID): two pages, and the id of a line of OLD, or \"a\".
The pages are of `spolvero-test--gen-rows', more often than not; or of
`spolvero-test--gen-pages'; or two that say nothing of one another."
  (sinopia-gen-map
   (pcase-lambda (`((,old ,new) ,n))
     (let ((ids (spolvero-page-ids old)))
       (list old new (if ids (nth (% n (length ids)) ids) "a"))))
   (sinopia-gen-tuple
    (list (sinopia-gen-one-of
           (list (spolvero-test--gen-rows)
                 (spolvero-test--gen-rows)
                 (spolvero-test--gen-pages)
                 (sinopia-gen-tuple (list (spolvero-test--gen-page) (spolvero-test--gen-page)))))
          (sinopia-gen-nat)))))

(defun spolvero-test--resting (law)
  "LAW, a function of OLD, NEW and ID, as a property of what the generator gives."
  (lambda (case) (apply law case)))

(sinopia-law-ert
 (sinopia-law 'spolvero-page-rest-stays-on-a-line-that-is-there
              "If the new page has the line, the point rests on it: on a page that did not change, too."
              (list (spolvero-test--gen-resting))
              (spolvero-test--resting
               (lambda (old new id)
                 (and (or (not (member id (spolvero-page-ids new)))
                          (equal (spolvero-page-rest old new id) (list id)))
                      (or (not (member id (spolvero-page-ids old)))
                          (equal (spolvero-page-rest old old id) (list id))))))))

(sinopia-law-ert
 (sinopia-law 'spolvero-page-rest-is-on-a-line-of-the-new-page
              "The point rests on a line of the new page; on none only if it has none to rest on."
              (list (spolvero-test--gen-resting))
              (spolvero-test--resting
               (lambda (old new id)
                 (let ((ids (spolvero-page-ids new)))
                   (pcase (spolvero-page-rest old new id)
                     ('nil (null ids))
                     (`(,rest) (and (member rest ids) t))))))))

(defun spolvero-test--row-of (page id)
  "The id of the row the line ID of PAGE is a detail of; or nil.
A detail is of the nearest row above it.  It is said again here, in another
way: the lines from ID up, to the first that is a row."
  (let* ((lines (spolvero-page-lines page))
         (above (reverse (seq-take-while (lambda (line) (not (equal (spolvero-line-id line) id)))
                                         lines)))
         (line (spolvero-page-line page id)))
    (and line
         (equal (nth 1 line) (spolvero-role-detail-line))
         (spolvero-line-id
          (seq-find (lambda (one) (equal (nth 1 one) (spolvero-role-row-line))) above)))))

(defconst spolvero-test--rest-nearest
  (sinopia-law 'spolvero-page-rest-is-the-nearest-that-is-left
               "If its line is gone the point rests on the nearest left after it, or else before it.
But a detail whose row is left: on its row."
               (list (spolvero-test--gen-resting))
               (spolvero-test--resting
                (lambda (old new id)
                  (let* ((olds (spolvero-page-ids old))
                         (news (spolvero-page-ids new))
                         (place (seq-position olds id))
                         (rest (car (spolvero-page-rest old new id)))
                         (to (and rest (seq-position olds rest)))
                         (row (spolvero-test--row-of old id))
                         (left (lambda (ids) (seq-filter (lambda (id) (member id news)) ids))))
                    (cond ((or (member id news) (null place) (null rest)) t)
                          ;; The detail of a row that is left.
                          ((and row (member row news)) (equal rest row))
                          ;; After it: none between the two is left.
                          ((and to (> to place))
                           (null (funcall left (seq-subseq olds (1+ place) to))))
                          ;; Before it: none after it is left, and none between the two.
                          (to (and (null (funcall left (nthcdr (1+ place) olds)))
                                   (null (funcall left (seq-subseq olds (1+ to) place)))))
                          ;; A line that was not there: none of the old ones is left.
                          (t (and (null (funcall left olds)) (equal rest (car news))))))))))

(sinopia-law-ert spolvero-test--rest-nearest)

(ert-deftest spolvero-page-rest-meets-each-way-of-resting ()
  "The laws of resting meet the line that stays, the one after, the one before, a new one, none."
  (let ((tally (sinopia-law-tally
                spolvero-test--rest-nearest
                (pcase-lambda (`(,old ,new ,id))
                  (let* ((olds (spolvero-page-ids old))
                         (place (seq-position olds id))
                         (rest (car (spolvero-page-rest old new id)))
                         (to (and rest (seq-position olds rest))))
                    (list (cond ((null rest) 'none)
                                ((equal rest id) 'stays)
                                ((equal rest (spolvero-test--row-of old id)) 'its-row)
                                ((and place to (> to place)) 'after)
                                ((and place to) 'before)
                                (t 'new))))))))
    (seq-do (lambda (class) (should (<= 5 (alist-get class tally 0))))
            '(none stays its-row after before new))))

(ert-deftest spolvero-page-rest-of-a-detail-is-its-row ()
  "Examples: the details are of the row above them, and one that goes leaves the point on it."
  (let* ((line (lambda (role id) (spolvero-line role (list id) nil nil)))
         (row (lambda (id) (funcall line (spolvero-role-row-line) id)))
         (detail (lambda (id) (funcall line (spolvero-role-detail-line) id)))
         (old (spolvero-page (list (funcall row "a") (funcall detail "a/1") (funcall detail "a/2")
                                   (funcall row "b"))
                             nil)))
    ;; The details close: not on the row after, which is nearer, but on their own.
    (should (equal (spolvero-page-rest old (spolvero-page (list (funcall row "a") (funcall row "b")) nil)
                                       "a/2")
                   '("a")))
    ;; One detail less: on the row, not on the detail that is left.
    (should (equal (spolvero-page-rest
                    old (spolvero-page (list (funcall row "a") (funcall detail "a/1") (funcall row "b"))
                                       nil)
                    "a/2")
                   '("a")))
    ;; The row went too: as for any line.
    (should (equal (spolvero-page-rest old (spolvero-page (list (funcall row "b")) nil) "a/2")
                   '("b")))
    ;; A detail with no row above it is a line as any other.
    (should (equal (spolvero-page-rest (spolvero-page (list (funcall detail "x") (funcall row "b")) nil)
                                       (spolvero-page (list (funcall row "b")) nil)
                                       "x")
                   '("b")))))

(ert-deftest spolvero-page-rest-examples ()
  "A line that goes leaves the point to the one after it; the last one, to the one before."
  (let ((page (lambda (&rest ids)
                (spolvero-page (seq-map (lambda (id)
                                          (spolvero-line (spolvero-role-row-line) (list id) nil nil))
                                        ids)
                               nil))))
    (should (equal (spolvero-page-rest (funcall page "a" "b" "c") (funcall page "a" "c") "b") '("c")))
    (should (equal (spolvero-page-rest (funcall page "a" "b" "c") (funcall page "a" "b") "c") '("b")))
    ;; A line that moved is the same line, if who gives the ids says so.
    (should (equal (spolvero-page-rest (funcall page "a" "b" "c") (funcall page "c" "a" "b") "b") '("b")))
    (should (equal (spolvero-page-rest (funcall page "a") (funcall page "x" "y") "a") '("x")))
    (should (equal (spolvero-page-rest (funcall page "a") (funcall page) "a") nil))))

;;;; Spolvero itself

(ert-deftest spolvero-keeps-to-the-good-parts ()
  "Spolvero is written in the subset of Emacs Lisp of Sinopia's tools/good-parts.el.
The check is Sinopia's, and is loaded from there: without it this is skipped."
  (skip-unless (fboundp 'sinopia-good-parts-check-file))
  (should (equal (seq-mapcat #'sinopia-good-parts-check-file
                             (directory-files (expand-file-name "lisp" spolvero-test--root)
                                              t "\\.el\\'"))
                 nil)))

(ert-deftest spolvero-libro-is-current ()
  "The answers written in the book (libro/*.org) are what Emacs answers now.
The examples are evaluated again in a clean Emacs (tools/libro.el); `make libro'
writes them back after a change."
  (let ((out (with-temp-buffer
               (list (call-process (expand-file-name invocation-name invocation-directory) nil t nil
                                   "--batch" "-Q"
                                   "-L" (expand-file-name "lisp" spolvero-test--root)
                                   "-L" (file-name-directory (locate-library "sinopia"))
                                   "-l" (expand-file-name "tools/libro.el" spolvero-test--root)
                                   "-f" "spolvero-libro-check")
                     (buffer-string)))))
    (should (equal out (list 0 (cadr out))))
    (should (string-match-p "the book is current" (cadr out)))))

(provide 'spolvero-test)
;;; spolvero-test.el ends here
