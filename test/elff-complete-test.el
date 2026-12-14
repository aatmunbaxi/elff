;;; elff-complete-test.el --- Tests for completion  -*- lexical-binding: t; -*-

;;; Commentary:

;; These tests check the completion tables and the read functions.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'elff-test-helper)
(require 'elff-complete)

(defmacro elff-complete-test--with-caps (&rest body)
  "Run BODY with the capability functions stubbed to read fixtures."
  `(cl-letf (((symbol-function 'elff-caps-encoders)
              (lambda () (elff-caps-parse-encoders (elff-test-read-fixture "encoders.txt"))))
             ((symbol-function 'elff-caps-codecs)
              (lambda () (elff-caps-parse-codecs (elff-test-read-fixture "codecs.txt"))))
             ((symbol-function 'elff-caps-muxers)
              (lambda () (elff-caps-parse-muxers (elff-test-read-fixture "muxers.txt"))))
             ((symbol-function 'elff-caps-encoder-options)
              (lambda (n) (when (equal n "h264_nvenc")
                            (elff-caps-parse-encoder-help
                             (elff-test-read-fixture "encoder-h264_nvenc.txt"))))))
     ,@body))

(ert-deftest elff-complete-encoder-candidates ()
  (elff-complete-test--with-caps
   (let ((c (elff-complete--encoder-candidates 'audio "webm")))
     (should (equal (car c) "copy"))
     (should (member "libopus" c))
     (should-not (member "aac" c)))
   (should (member "aac" (elff-complete--encoder-candidates 'audio "nut")))))

(ert-deftest elff-complete-metadata ()
  (elff-complete-test--with-caps
   (let* ((tbl (elff-complete--encoder-table 'video nil))
          (md (cdr (funcall tbl "" nil 'metadata))))
     (should (eq (alist-get 'category md) 'ffmpeg-encoder))
     (should (string-match-p "Encodes H.264 video with the CPU"
                             (funcall (alist-get 'annotation-function md) "libx264")))
     (should (equal (funcall (alist-get 'group-function md) "h264_nvenc" nil) "NVIDIA GPU"))
     (should (equal (funcall (alist-get 'group-function md) "libx264" nil) "Software"))
     (should (equal (funcall (alist-get 'group-function md) "copy" nil) "Copy")))))

(ert-deftest elff-complete-option-values ()
  (elff-complete-test--with-caps
   (should (member "slow" (elff-complete--option-values "h264_nvenc" "preset")))
   (should (member "veryslow" (elff-complete--option-values "libx264" "preset")))
   (should (null (elff-complete--option-values "libx264" "crf")))))

(ert-deftest elff-complete-read-option-value-free-text ()
  (elff-complete-test--with-caps
   (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "20"))
             ((symbol-function 'completing-read) (lambda (&rest _) (error "Not expected"))))
     (should (equal (elff-read-option-value "libx264" "crf") "20")))))

(ert-deftest elff-complete-read-container-groups ()
  (elff-complete-test--with-caps
   (let (seen md)
     (cl-letf (((symbol-function 'completing-read)
                (lambda (_p coll &rest _)
                  (setq seen (all-completions "" coll)
                        md (cdr (funcall coll "" nil 'metadata)))
                  "mp4")))
       (should (equal (elff-read-container) "mp4"))
       (should (equal (car seen) "mp4"))
       (should (equal (funcall (alist-get 'group-function md) "matroska" nil) "Common"))
       (should (equal (funcall (alist-get 'group-function md) "nut" nil) "Other"))
       (should (member "nut" seen))))))


;;;; Filters

(defmacro elff-complete-test--with-answers (names values &rest body)
  "Run BODY with `completing-read' and `read-string' reading queued answers.
NAMES and VALUES are lists of answers for the option names and the
values.  The macro binds the variable `prompts' to the list of value prompts."
  (declare (indent 2))
  `(let ((names ,names) (values ,values) (prompts nil))
     (cl-letf (((symbol-function 'completing-read)
                (lambda (prompt &rest _)
                  (if (string-prefix-p "Value" prompt)
                      (progn (push prompt prompts) (pop values))
                    (pop names))))
               ((symbol-function 'read-string)
                (lambda (prompt &rest _) (push prompt prompts) (pop values))))
       ,@body)))

(defmacro elff-complete-test--with-filter (name fixture &rest body)
  "Run BODY with the filter NAME and the help in FIXTURE stubbed."
  (declare (indent 2))
  `(cl-letf (((symbol-function 'elff-caps-filter-help)
              (lambda (_) (elff-caps-parse-filter-help
                           (elff-test-read-fixture ,fixture))))
             ((symbol-function 'elff-caps-filter)
              (lambda (_) (cl-find ,name (elff-caps-parse-filters
                                          (elff-test-read-fixture "filters.txt"))
                                   :key (lambda (f) (plist-get f :name)) :test #'equal))))
     ,@body))

(ert-deftest elff-complete-filter-value-valid ()
  (let ((dir '(:name "dir" :type "int" :min "0" :max "7"
               :values (("cclock_flip" . "") ("clock" . "")))))
    (should-not (elff-filter-value-valid-p dir "3"))
    (should-not (elff-filter-value-valid-p dir "clock"))
    (should (stringp (elff-filter-value-valid-p dir "9")))
    (should (stringp (elff-filter-value-valid-p dir "abc"))))
  (let ((f '(:name "f" :type "float" :min "0" :max "1")))
    (should-not (elff-filter-value-valid-p f "0.5"))
    (should (stringp (elff-filter-value-valid-p f "1.5"))))
  (let ((f '(:name "f" :type "float" :min "0" :max "1"))
        (i '(:name "i" :type "int" :min "0" :max "7")))
    (dolist (v '(".5" "1e-3" "2*3" "44.1k" "0x10" "1/3" "PI"))
      (should-not (elff-filter-value-valid-p f v)))
    (should-not (elff-filter-value-valid-p i "+1"))
    (should (stringp (elff-filter-value-valid-p i "2.5")))
    (should (stringp (elff-filter-value-valid-p i "-3")))
    (should (stringp (elff-filter-value-valid-p f "abc"))))
  (let ((b '(:name "b" :type "boolean")))
    (dolist (v '("yes" "off" "On" "AUTO" "enable" "n"))
      (should-not (elff-filter-value-valid-p b v)))
    (should-not (elff-filter-value-valid-p b "true"))
    (should-not (elff-filter-value-valid-p b "0"))
    (should (stringp (elff-filter-value-valid-p b "maybe"))))
  (should-not (elff-filter-value-valid-p
               '(:name "x" :type "string") "(in_w-out_w)/2")))

(ert-deftest elff-complete-read-filter ()
  (let ((filters (elff-caps-parse-filters
                  (elff-test-read-fixture "filters.txt"))))
    (cl-letf (((symbol-function 'completing-read)
               (lambda (_p coll _pred require-match &rest _)
                 (should (eq require-match t))
                 (let ((md (cdr (funcall coll "" nil 'metadata))))
                   (should (eq (alist-get 'category md) 'ffmpeg-filter))
                   (should (string-prefix-p
                            (concat "  V->V")
                            (substring-no-properties
                             (funcall (alist-get 'annotation-function md) "crop")))))
                 "crop")))
      (should (equal (elff-read-filter filters) "crop")))))

(ert-deftest elff-complete-read-filter-args ()
  (elff-complete-test--with-filter "crop" "filter-crop.txt"
    (elff-complete-test--with-answers '("w" "h" "") '("100" "50")
      (should (equal (elff-read-filter-args "crop")
                     '(("w" . "100") ("h" . "50")))))
    (elff-complete-test--with-answers '("w" "") '("")
      (should-not (elff-read-filter-args "crop" (list (cons "w" "100")))))
    ;; Keyed args keep their order.  Positional args stay.
    (elff-complete-test--with-answers '("w" "") '("7")
      (should (equal (elff-read-filter-args
                      "crop" (list (cons nil "p") (cons "w" "100") (cons "h" "50")))
                     '((nil . "p") ("w" . "7") ("h" . "50")))))))

(ert-deftest elff-complete-read-filter-args-done ()
  ;; Vertico and similar UIs select the first candidate on RET, so the
  ;; first candidate must end the loop.
  (elff-complete-test--with-filter "crop" "filter-crop.txt"
    (let ((names '("w" "(done)")) (firsts nil))
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (prompt coll &rest _)
                   (if (string-prefix-p "Value" prompt)
                       "100"
                     (push (car (all-completions "" coll)) firsts)
                     (pop names))))
                ((symbol-function 'read-string) (lambda (&rest _) "100")))
        (should (equal (elff-read-filter-args "crop")
                       '(("w" . "100"))))
        (should (equal firsts '("(done)" "(done)")))))))

(ert-deftest elff-complete-read-filter-args-keeps-input ()
  (elff-complete-test--with-filter "crop" "filter-crop.txt"
    (let ((args (list (cons nil "p") (cons "w" "100"))))
      (elff-complete-test--with-answers '("w" "") '("7")
        (should (equal (elff-read-filter-args "crop" args)
                       '((nil . "p") ("w" . "7")))))
      (should (equal args '((nil . "p") ("w" . "100")))))))

(ert-deftest elff-complete-read-filter-args-annotations ()
  (elff-complete-test--with-filter "overlay" "filter-overlay.txt"
    (cl-letf (((symbol-function 'completing-read)
               (lambda (_p coll &rest _)
                 (let ((f (alist-get 'annotation-function
                                     (cdr (funcall coll "" nil 'metadata)))))
                   (should (equal (substring-no-properties (funcall f "enable"))
                                  "  Type: string. Expression that enables the filter."))
                   (should (string-prefix-p "  Type: " (substring-no-properties (funcall f "x")))))
                 "")))
      (elff-read-filter-args "overlay"))))

(ert-deftest elff-complete-read-filter-args-invalid ()
  (elff-complete-test--with-filter "transpose" "filter-transpose.txt"
    (cl-letf (((symbol-function 'message) #'ignore)
              ((symbol-function 'sit-for) #'ignore))
      (elff-complete-test--with-answers '("dir" "") '("9" "clock")
        (should (equal (elff-read-filter-args "transpose")
                       '(("dir" . "clock"))))))))

(ert-deftest elff-complete-read-filter-args-one-option ()
  ;; One option and no timeline: the function skips the name prompt.
  (elff-complete-test--with-filter "transpose" "filter-transpose.txt"
    (cl-letf (((symbol-function 'elff-caps-filter-help)
               (lambda (_) (list :options (list (list :name "dir" :type "string"))))))
      (elff-complete-test--with-answers nil '("x")
        (should (equal (elff-read-filter-args "transpose")
                       '(("dir" . "x"))))))))

(ert-deftest elff-complete-read-filter-args-enable ()
  ;; A timeline filter offers the enable option.
  (elff-complete-test--with-filter "overlay" "filter-overlay.txt"
    (elff-complete-test--with-answers '("enable" "") '("between(t,10,20)")
      (should (equal (elff-read-filter-args "overlay")
                     '(("enable" . "between(t,10,20)"))))
      (should (string-match-p "between" (car prompts))))))

(ert-deftest elff-complete-read-pad ()
  (let ((pads '((:label "0:v" :type video :source input :text "Input file a.mkv." :used nil)
                (:label "[v1]" :type video :source filter :text "Output of crop." :used t))))
    (cl-letf (((symbol-function 'completing-read)
               (lambda (_p coll &rest _)
                 (let ((md (cdr (funcall coll "" nil 'metadata))))
                   (should (equal (substring-no-properties
                                   (funcall (alist-get 'annotation-function md) "[v1]"))
                                  "  Video.  Output of crop.")))
                 "[v1]")))
      (should (equal (elff-read-pad "Pad: " pads) "[v1]")))))

(ert-deftest elff-complete-history-text-one-line ()
  "A wrapped shell command shows as one line in the history."
  (should (equal (elff--history-text
                  '(:shell "ffmpeg -i a.mkv \\\n    -c:v libx264 \\\n    out.mp4"))
                 "ffmpeg -i a.mkv -c:v libx264 out.mp4")))

(provide 'elff-complete-test)
;;; elff-complete-test.el ends here
