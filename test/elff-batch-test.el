;;; elff-batch-test.el --- Tests for the batch report  -*- lexical-binding: t; -*-

;;; Commentary:

;; These tests check the report of the files of a batch that differ
;; from the stream table, the header line, and the report buffer.  They
;; stub ffprobe with fixtures.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'elff-test-helper)
(require 'elff)

(defvar elff-batch-test--probes nil
  "The list of the files that the stub of ffprobe read.")

(defun elff-batch-test--swapped ()
  "Return the text of the multi-stream fixture with swapped languages."
  (let ((text (elff-test-read-fixture "probe-multi.json")))
    (dolist (pair '(("\"eng\"" . "\"@@\"") ("\"jpn\"" . "\"eng\"")
                    ("\"@@\"" . "\"jpn\"")))
      (setq text (string-replace (car pair) (cdr pair) text)))
    text))

(defun elff-batch-test--probe (file &optional input)
  "Return the media of FILE from a fixture, as the stub of `elff-probe'.
The file name decides the fixture.  INPUT is the input number."
  (push file elff-batch-test--probes)
  (elff-probe-parse
   (cond ((string-match-p "movie" file) (elff-test-read-fixture "probe-movie.json"))
         ((string-match-p "swap" file) (elff-batch-test--swapped))
         ((string-match-p "commentary" file) (elff-test-read-fixture "probe-cover.json"))
         (t (elff-test-read-fixture "probe-multi.json")))
   file input))

(defmacro elff-batch-test--with-session (var files sources &rest body)
  "Run BODY with VAR bound to a session on FILES.
The command of the session has SOURCES as the sources of its entries."
  (declare (indent 3))
  `(elff-test-with-caps
     (let ((elff-batch-test--probes nil)
           (elff-filter-check nil))
       (cl-letf (((symbol-function 'elff-probe) #'elff-batch-test--probe))
         (let ((,var (elff-session-new ,files)))
           (when ,sources
             (elff-test-set-sources (elff-session-cmd ,var) ,sources))
           ,@body)))))

(ert-deftest elff-batch-report ()
  (elff-batch-test--with-session s '("/n/a.mkv" "/n/movie.mkv" "/n/swap.mkv")
      '("0:v:0" "0:a:0" "0:a:1")
    (let ((report (elff-batch-report s)))
      (should (equal (mapcar #'car report) '("/n/movie.mkv" "/n/swap.mkv")))
      (should (equal (cdr (assoc "/n/movie.mkv" report))
                     '("0:a:1 is missing")))
      (should (equal (cdr (assoc "/n/swap.mkv" report))
                     '("a:0 is jpn, not eng" "a:1 is eng, not jpn"))))))

(ert-deftest elff-batch-header-line ()
  (elff-batch-test--with-session s '("/n/a.mkv" "/n/movie.mkv" "/n/swap.mkv")
      '("0:v:0" "0:a:0" "0:a:1")
    (should (equal (car (split-string (elff--header s) "\n"))
                   "Batch: 3 files.  The table shows a.mkv.  2 files differ (L: show)."))))

(ert-deftest elff-batch-header-line-variants ()
  (elff-batch-test--with-session s '("/n/a.mkv" "/n/b.mkv")
      '("0:v:0" "0:a:0" "0:a:1")
    (should (equal (car (split-string (elff--header s) "\n"))
                   "Batch: 2 files.  The table shows a.mkv.  All files match the table.")))
  (elff-batch-test--with-session s '("/n/a.mkv" "/n/movie.mkv")
      '("0:v:0" "0:a:0" "0:a:1")
    (should (equal (car (split-string (elff--header s) "\n"))
                   "Batch: 2 files.  The table shows a.mkv.  1 file differs (L: show).")))
  (elff-batch-test--with-session s '("/n/a.mkv")
      '("0:v:0" "0:a:0" "0:a:1")
    (should-not (string-match-p "Batch" (elff--header s)))))

(ert-deftest elff-batch-report-more-streams ()
  (elff-batch-test--with-session s '("/n/movie.mkv" "/n/a.mkv") nil
    (let ((notes (cdr (assoc "/n/a.mkv" (elff-batch-report s)))))
      (should (member "has 2 audio streams.  The table has 1" notes))
      (should (member "has 1 attachment stream.  The table has 0" notes)))))

(ert-deftest elff-batch-report-missing-outside-file ()
  (elff-batch-test--with-session s '("/n/a.mkv" "/n/b.mkv") nil
    (elff-add-input (elff-session-cmd s) "{dir}/{base}.commentary.mka"
                    (elff-batch-test--probe "/n/a.commentary.mka" 1))
    (setf (elff-session-media s)
          (append (elff-session-media s)
                  (list (elff-batch-test--probe "/n/a.commentary.mka" 1))))
    (cl-letf (((symbol-function 'file-exists-p)
               (lambda (f) (equal f "/n/a.commentary.mka"))))
      (should (equal (elff-batch-report s)
                     '(("/n/b.mkv"
                        "b.commentary.mka not found.  This file is skipped")))))))

(ert-deftest elff-batch-report-skipped-file ()
  (elff-batch-test--with-session s '("/n/a.mkv" "/n/movie.mkv") '("0:a:1")
    (should (equal (cdr (assoc "/n/movie.mkv" (elff-batch-report s)))
                   '("0:a:1 is missing"
                     "has no stream for the output.  This file is skipped")))))

(ert-deftest elff-batch-report-cache ()
  (elff-batch-test--with-session s '("/n/a.mkv" "/n/movie.mkv") '("0:a:1")
    (elff-batch-report s)
    (let ((count (length elff-batch-test--probes)))
      (elff-batch-report s)
      (should (= (length elff-batch-test--probes) count))
      (elff-set-file-tag (elff-session-cmd s) "title" "x")
      (elff-batch-report s)
      ;; A new command recomputes the notes.  It does not probe again.
      (should (= (length elff-batch-test--probes) count))
      (setq count (length elff-batch-test--probes))
      (setf (elff-session-files s) '("/n/a.mkv" "/n/swap.mkv"))
      (elff-batch-report s)
      (should (> (length elff-batch-test--probes) count)))))

(ert-deftest elff-batch-report-cache-outside-file ()
  (let* ((dir (make-temp-file "fft" t))
         (outside (expand-file-name "a.commentary.mka" dir))
         (a (expand-file-name "a.mkv" dir)))
    (write-region "" nil outside)
    (set-file-times outside '(1 0))
    (unwind-protect
        (elff-batch-test--with-session s (list a (expand-file-name "b.mkv" dir)) nil
          (elff-add-input (elff-session-cmd s) "{dir}/{base}.commentary.mka"
                          (elff-batch-test--probe outside 1))
          (elff-batch-report s)
          (let ((count (length elff-batch-test--probes)))
            (elff-batch-report s)
            (should (= (length elff-batch-test--probes) count))
            (set-file-times outside '(2 0))
            (elff-batch-report s)
            (should (> (length elff-batch-test--probes) count)))
          (let ((count (length elff-batch-test--probes)))
            (elff-set-file-tag (elff-session-cmd s) "title" "y")
            (elff-batch-report s)
            (should (= (length elff-batch-test--probes) count))))
      (delete-directory dir t))))

(ert-deftest elff-batch-buffer ()
  (elff-batch-test--with-session s '("/n/a.mkv" "/n/movie.mkv") '("0:v:0" "0:a:1")
    (cl-letf (((symbol-function 'pop-to-buffer) #'ignore))
      (elff-batch-show s))
    (with-current-buffer "*elff batch*"
      (should (string-match-p "^movie.mkv +0:a:1 is missing$" (buffer-string)))
      (should-not (string-match-p "a.mkv +0" (buffer-string))))
    (kill-buffer "*elff batch*")))

(provide 'elff-batch-test)
;;; elff-batch-test.el ends here
