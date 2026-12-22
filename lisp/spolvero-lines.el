;;; spolvero-lines.el --- From the lines that are there to the lines that should be  -*- lexical-binding: t; -*-

;; Package-Requires: ((emacs "30.1") (sinopia "0.1.0"))

;;; Commentary:
;; A buffer that shows a model is written again when the model changes.  Erasing it and writing
;; it whole is the short way, and it loses what Emacs keeps in the text: the point, the point
;; of every other window, where each window begins, the markers of whoever put one.  They are
;; positions, and a position in a text that was erased is the beginning of the buffer.
;;
;; Here the buffer is written again by what changed, and by nothing else.  The text is lines:
;; `spolvero-lines-edit' takes the lines that are there and the lines that should be, and gives
;; an edit of Sinopia that makes the first into the second.  A line that is in both, in the
;; same order, is not touched: a position on it stays where it was.  Nothing is done here: the
;; edit is a value, and the one place that does it is `sinopia-edit-apply'.
;;
;; A line is a string with no newline in it.  Its properties are part of it: a line that
;; changes face and not text is another line, and is written again.
;;
;; Where the text changes is chosen for the point.  Lines put where none was go after the line
;; before them, and not before the line after them: a point at the beginning of that line
;; stays on it.  Lines put in place of others take their place: a point that was on those is
;; at the beginning of these.  Lines dropped leave the point at the beginning of the line after
;; them, or at the end of the one before if they were the last.
;; One case is left: lines put before the first line of the buffer, with the point at the
;; beginning of the buffer.  Emacs leaves it before what is inserted there.
;; ponytail: a line that changed is written whole; inside the line when a column is worth keeping.

;;; Code:

(require 'seq)
(require 'subr-x)
(require 'sinopia-sum)
(require 'sinopia-edit)

;;;; Lines

(defun spolvero-lines-p (value)
  "Whether VALUE is lines: a list of strings, none with a newline in it."
  (and (proper-list-p value)
       (seq-every-p (lambda (line) (and (stringp line) (not (string-search "\n" line)))) value)))

(defun spolvero-lines--checked (value)
  "VALUE if it is lines; otherwise (wrong-type-argument spolvero-lines-p VALUE)."
  (if (spolvero-lines-p value)
      value
    (signal 'wrong-type-argument (list 'spolvero-lines-p value))))

(defun spolvero-lines-text (lines)
  "The text of LINES, one under the other, with no newline after the last.
What is not lines is refused: see `spolvero-lines-p'."
  (string-join (spolvero-lines--checked lines) "\n"))

;;;; The script: which lines are kept, dropped, put

(defconst spolvero-lines-most 250000
  "The size of the largest table that is filled to find which lines to keep.
It is the lines not shared at the two ends, the old ones by the new ones.  Past
it nothing in between is kept: the edit is as right, and larger.")

(defun spolvero-lines--shared (olds news)
  "How many lines OLDS and NEWS begin with that are the same."
  (named-let next ((olds olds) (news news) (count 0))
    (if (and olds news (equal-including-properties (car olds) (car news)))
        (next (cdr olds) (cdr news) (1+ count))
      count)))

(defun spolvero-lines--row (line news below)
  "The row of the old line LINE against the lines NEWS, from the row BELOW it.
A row has, for each place in NEWS and for one past the last, how many lines can
be kept of the old ones from LINE on and of the new ones from that place on."
  (named-let next ((news (reverse news)) (below (reverse below)) (row (list 0)))
    (if (null news)
        row
      (next (cdr news) (cdr below)
            (cons (if (equal-including-properties line (car news))
                      (1+ (car below))
                    (max (cadr below) (car row)))
                  row)))))

(defun spolvero-lines--table (olds news)
  "The rows of OLDS against NEWS, the first of the first line, and one for no line."
  (seq-reduce (lambda (rows line) (cons (spolvero-lines--row line news (car rows)) rows))
              (reverse olds)
              (list (make-list (1+ (length news)) 0))))

(defun spolvero-lines--between (olds news)
  "The script from OLDS to NEWS that keeps as many lines as can be kept.
A list of (keep . LINE), (drop . LINE) and (put . LINE), in the order of the
text."
  (let ((drops (lambda (lines) (seq-map (lambda (line) (cons 'drop line)) lines)))
        (puts (lambda (lines) (seq-map (lambda (line) (cons 'put line)) lines))))
    (if (> (* (length olds) (length news)) spolvero-lines-most)
        (append (funcall drops olds) (funcall puts news))
      (named-let next ((olds olds) (news news) (rows (spolvero-lines--table olds news))
                       (place 0) (script nil))
        (cond ((null olds) (append (reverse script) (funcall puts news)))
              ((null news) (append (reverse script) (funcall drops olds)))
              ((equal-including-properties (car olds) (car news))
               (next (cdr olds) (cdr news) (cdr rows) (1+ place)
                     (cons (cons 'keep (car olds)) script)))
              ;; Dropping the old line keeps as many as putting the new one: drop.
              ((>= (nth place (cadr rows)) (nth (1+ place) (car rows)))
               (next (cdr olds) news (cdr rows) place (cons (cons 'drop (car olds)) script)))
              (t (next olds (cdr news) rows (1+ place) (cons (cons 'put (car news)) script))))))))

(defun spolvero-lines-script (olds news)
  "The script from the lines OLDS to the lines NEWS.
A list of (keep . LINE), (drop . LINE) and (put . LINE), in the order of the
text: the kept and the dropped are OLDS, the kept and the put are NEWS.  As
many lines are kept as can be, in the order they have in both.  Two lines are
the same if they are `equal-including-properties'."
  (let* ((olds (spolvero-lines--checked olds))
         (news (spolvero-lines--checked news))
         (head (spolvero-lines--shared olds news))
         (olds-left (nthcdr head olds))
         (news-left (nthcdr head news))
         (tail (spolvero-lines--shared (reverse olds-left) (reverse news-left)))
         (keeps (lambda (lines) (seq-map (lambda (line) (cons 'keep line)) lines))))
    (append (funcall keeps (seq-take olds head))
            (spolvero-lines--between (seq-take olds-left (- (length olds-left) tail))
                                     (seq-take news-left (- (length news-left) tail)))
            (funcall keeps (last olds tail)))))

;;;; From the script to the edit

(defun spolvero-lines--runs (script)
  "SCRIPT by runs: (keep LINES) and (change DROPPED PUT), one after the other.
Between two runs that keep there is one that changes, and the other way."
  (named-let next ((rest script) (runs nil))
    (pcase rest
      ('nil (reverse runs))
      (`((keep . ,_) . ,_)
       (let ((kept (seq-take-while (lambda (step) (eq (car step) 'keep)) rest)))
         (next (nthcdr (length kept) rest) (cons (list 'keep (seq-map #'cdr kept)) runs))))
      (_
       (let* ((changed (seq-take-while (lambda (step) (not (eq (car step) 'keep))) rest))
              (of (lambda (kind)
                    (seq-map #'cdr (seq-filter (lambda (step) (eq (car step) kind)) changed)))))
         (next (nthcdr (length changed) rest)
               (cons (list 'change (funcall of 'drop) (funcall of 'put)) runs)))))))

(defun spolvero-lines--width (lines)
  "How many characters LINES take in a text, each with its newline."
  (seq-reduce (lambda (width line) (+ width (length line) 1)) lines 0))

(defun spolvero-lines--replacement (position first last dropped put)
  "The replacement (BEG END NEW) that drops DROPPED and puts PUT at POSITION.
POSITION is where the first line dropped begins, or would.  FIRST says no line
comes before them, LAST that none comes after.
Lines put in place of others take their place, and no newline is touched.
Lines dropped go with the newline after them, or the one before if they are the
last.  Lines put where none was go after the line before them, with a newline
before each: a point at the beginning of the line after stays on it.  If no
line is before them, they go before the first."
  (let ((end (+ position (spolvero-lines--width dropped)))
        (each (lambda (around) (apply #'concat (seq-map around put)))))
    (cond ((and dropped put) (list position (1- end) (string-join put "\n")))
          ((and dropped last (not first)) (list (1- position) (1- end) ""))
          (dropped (list position (if last (1- end) end) ""))
          ((not first)
           (list (1- position) (1- position) (funcall each (lambda (line) (concat "\n" line)))))
          ;; There was no line at all: the text is the lines put.
          (last (list position position (string-join put "\n")))
          (t (list position position (funcall each (lambda (line) (concat line "\n"))))))))

(defun spolvero-lines--joined (replacements)
  "REPLACEMENTS, in order, with each two that meet made one.
Two meet when one ends where the next begins: nothing is kept between them."
  (reverse
   (seq-reduce (lambda (done replacement)
                 (pcase-let ((`(,beg ,end ,new) replacement))
                   (pcase done
                     ((and `((,beg0 ,end0 ,new0) . ,before) (guard (= end0 beg)))
                      (cons (list beg0 end (concat new0 new)) before))
                     (_ (cons replacement done)))))
               replacements nil)))

(defun spolvero-lines-edit (olds news &optional start)
  "The edit that makes the text of the lines OLDS into the text of the lines NEWS.
It is an edit of Sinopia, on the text `spolvero-lines-text' gives of OLDS, whose
first character is at START, 1 if not given: `sinopia-edit-apply' does it, and
`sinopia-edit-denote' says what it means.  A line that `spolvero-lines-script'
keeps is not touched.  What is not lines is refused: see `spolvero-lines-p'."
  (let* ((runs (spolvero-lines--runs (spolvero-lines-script olds news)))
         (start (or start 1))
         (replacements
          (named-let next ((runs runs) (position start) (found nil))
            (pcase runs
              ('nil (reverse found))
              (`((keep ,lines) . ,rest)
               (next rest (+ position (spolvero-lines--width lines)) found))
              (`((change ,dropped ,put) . ,rest)
               (next rest (+ position (spolvero-lines--width dropped))
                     (cons (spolvero-lines--replacement position (= position start) (null rest)
                                                        dropped put)
                           found)))))))
    (seq-mapcat (pcase-lambda (`(,beg ,end ,new)) (sinopia-edit beg end new))
                ;; One that puts nothing in place of nothing is no replacement.
                (seq-remove (pcase-lambda (`(,beg ,end ,new)) (and (= beg end) (string-empty-p new)))
                            (spolvero-lines--joined replacements)))))

(provide 'spolvero-lines)
;;; spolvero-lines.el ends here
