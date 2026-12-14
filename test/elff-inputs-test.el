;;; elff-inputs-test.el --- Tests for outside input files  -*- lexical-binding: t; -*-

;;; Commentary:

;; These tests check the functions that add, remove, and apply the
;; outside input files of a command.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'elff-test-helper)
(require 'elff-model)
(require 'elff-probe)
(require 'elff-streams)
(require 'elff-apply)
(require 'elff-tasks)
(require 'elff-render)
(require 'elff-menu)
(require 'elff-graph)

(defun elff-inputs-test--media (name file &optional input)
  "Return the media of the fixture NAME for FILE and input INPUT."
  (elff-probe-parse (elff-test-read-fixture name) file input))

(defun elff-inputs-test--cmd ()
  "Return a command for the multi-stream fixture."
  (make-elff-cmd
   :inputs (list (make-elff-input :file "" :kind 'main))
   :outputs (list (make-elff-output
                   :file "{base}-x.mkv"
                   :streams (elff-entries-for-media
                             (elff-inputs-test--media
                              "probe-multi.json" "/d/ep1.mkv"))))))

(defun elff-inputs-test--sources (cmd)
  "Return the sources of the entries of CMD."
  (mapcar (lambda (e) (plist-get e :source)) (elff-cmd-entries cmd)))

(ert-deftest elff-inputs-kind ()
  (should (eq (elff-media-input-kind (elff-inputs-test--media "probe-cover.json" "/d/c.mka"))
              'media))
  (should (eq (elff-media-input-kind (elff-inputs-test--media "probe-image.json" "/d/c.png"))
              'image))
  (should (eq (elff-media-input-kind (elff-inputs-test--media "probe-ffmetadata.json" "/d/m.txt"))
              'metadata)))

(ert-deftest elff-inputs-expand-tokens ()
  (should (equal (elff-expand-tokens "{dir}/{base}.{ext}-{n}" "/d/ep1.mkv" 2)
                 "/d/ep1.mkv-2"))
  (should (equal (elff-expand-tokens "x/{base}" "/d/ep1.mkv") "x/ep1")))

(ert-deftest elff-inputs-add-commentary ()
  (let* ((cmd (elff-inputs-test--cmd))
         (n (length (elff-cmd-entries cmd))))
    (elff-add-input cmd "{dir}/{base}.commentary.mka"
                    (elff-inputs-test--media "probe-cover.json" "/d/x.mka" 1))
    (should (= (length (elff-cmd-inputs cmd)) 2))
    (should (eq (elff-input-kind (nth 1 (elff-cmd-inputs cmd))) 'media))
    (should (equal (last (elff-inputs-test--sources cmd) 2) '("1:a:0" "1:v:0")))
    (should (= (length (elff-cmd-entries cmd)) (+ n 2)))
    (let ((argv (elff-render (elff-apply cmd "/d/ep1.mkv"))))
      (should (member "/d/ep1.commentary.mka" argv))
      (should (equal (cl-count "-i" argv :test (function equal)) 2)))))

(ert-deftest elff-inputs-metadata-no-entries ()
  (let ((cmd (elff-inputs-test--cmd)))
    (let ((before (elff-inputs-test--sources cmd)))
      (elff-add-input cmd "{base}.txt"
                      (elff-inputs-test--media "probe-ffmetadata.json" "/d/m.txt" 1))
      (should (equal (elff-inputs-test--sources cmd) before))
      (should (eq (elff-input-kind (nth 1 (elff-cmd-inputs cmd))) 'metadata)))))

(ert-deftest elff-inputs-image-loops-no-trim ()
  (let ((cmd (elff-inputs-test--cmd)))
    (elff-add-input cmd "/d/pic.png"
                    (elff-inputs-test--media "probe-image.json" "/d/pic.png" 1))
    (elff-set-trim cmd "10" "20" 'accurate)
    (let* ((argv (elff-render (elff-apply cmd "/d/ep1.mkv")))
           (first-i (cl-position "-i" argv :test #'equal))
           (second-i (cl-position "-i" argv :test #'equal :start (1+ first-i))))
      (should (equal (cl-subseq argv (- first-i 4) first-i)
                     '("-ss" "10" "-to" "20")))
      (should (equal (cl-subseq argv (- second-i 2) second-i) '("-loop" "1")))
      (should-not (member "-ss" (cl-subseq argv first-i))))))

(ert-deftest elff-inputs-trim-media-input ()
  (let ((cmd (elff-inputs-test--cmd)))
    (elff-add-input cmd "/d/c.mka"
                    (elff-inputs-test--media "probe-cover.json" "/d/c.mka" 1))
    (elff-set-trim cmd "10" nil 'accurate)
    (let ((new (elff-apply cmd "/d/ep1.mkv")))
      (should (equal (elff-opt-get (elff-input-opts (nth 1 (elff-cmd-inputs new))) "ss")
                     "10")))))

(ert-deftest elff-inputs-remove-renumbers ()
  (let ((cmd (elff-inputs-test--cmd)))
    (elff-add-input cmd "/d/a.mka"
                    (elff-inputs-test--media "probe-cover.json" "/d/a.mka" 1))
    (elff-add-input cmd "/d/b.png"
                    (elff-inputs-test--media "probe-image.json" "/d/b.png" 2))
    (should (member "2:v:0" (elff-inputs-test--sources cmd)))
    (elff-remove-input cmd 1)
    (should (= (length (elff-cmd-inputs cmd)) 2))
    (should (member "1:v:0" (elff-inputs-test--sources cmd)))
    (should-not (cl-some (lambda (s) (string-prefix-p "2:" s))
                         (elff-inputs-test--sources cmd)))
    (should-not (member "1:a:0" (elff-inputs-test--sources cmd)))))

(ert-deftest elff-inputs-remove-renumbers-graph ()
  (let ((cmd (elff-inputs-test--cmd)))
    (elff-add-input cmd "/d/a.mka"
                    (elff-inputs-test--media "probe-cover.json" "/d/a.mka" 1))
    (elff-add-input cmd "/d/b.png"
                    (elff-inputs-test--media "probe-image.json" "/d/b.png" 2))
    (setf (elff-cmd-graph cmd)
          (list (make-elff-chain :in '("2:v:0") :out '("v1")
                                 :filters '(("hflip")))))
    (elff-remove-input cmd 1)
    (should (equal (elff-chain-in (car (elff-cmd-graph cmd))) '("1:v:0")))
    (let ((err (should-error (elff-remove-input cmd 1) :type 'user-error)))
      (should (equal (cadr err)
                     "The filter graph uses input 1.  Remove those filters first")))))

(ert-deftest elff-inputs-remove-main-refused ()
  (should-error (elff-remove-input (elff-inputs-test--cmd) 0) :type 'user-error))

(ert-deftest elff-inputs-set-input-opt ()
  (let ((cmd (elff-inputs-test--cmd)))
    (elff-add-input cmd "/d/a.srt"
                    (elff-inputs-test--media "probe-cover.json" "/d/a.srt" 1))
    (elff-set-input-opt cmd 1 "itsoffset" "2.5")
    (should (equal (elff-opt-get (elff-input-opts (nth 1 (elff-cmd-inputs cmd)))
                                 "itsoffset")
                   "2.5"))
    (elff-set-input-opt cmd 1 "itsoffset" nil)
    (should-not (elff-opt-has-p (elff-input-opts (nth 1 (elff-cmd-inputs cmd)))
                                "itsoffset"))
    (should-error (elff-set-input-opt cmd 1 "bogus" "1") :type 'user-error)))

(ert-deftest elff-inputs-probe-inputs-missing ()
  (let* ((dir (make-temp-file "ffi" t))
         (main (expand-file-name "a.mkv" dir))
         (cmd (elff-inputs-test--cmd)))
    (unwind-protect
        (cl-letf (((symbol-function 'elff-probe)
                   (lambda (f &optional n)
                     (elff-inputs-test--media "probe-cover.json" f n))))
          (elff-add-input cmd "{dir}/{base}.en.srt"
                          (elff-inputs-test--media "probe-cover.json" "/x" 1))
          (let ((err (should-error (elff-probe-inputs cmd main) :type 'user-error)))
            (should (equal (cadr err)
                           (format "The file %s/a.en.srt does not exist" dir))))
          (write-region "" nil (expand-file-name "a.en.srt" dir))
          (should (= (length (elff-probe-inputs cmd main)) 2)))
      (delete-directory dir t))))

(ert-deftest elff-inputs-missing-outside-file-skips ()
  (let* ((dir (make-temp-file "ffi" t))
         (a (expand-file-name "a.mkv" dir))
         (b (expand-file-name "b.mkv" dir))
         (cmd (elff-inputs-test--cmd))
         (elff-history nil)
         captured)
    (unwind-protect
        (cl-letf (((symbol-function 'elff-probe)
                   (lambda (f &optional n)
                     (if (string-match-p "\\.srt\\'" f)
                         (elff-inputs-test--media "probe-cover.json" f n)
                       (elff-inputs-test--media "probe-multi.json" f n))))
                  ((symbol-function 'elff-run-queue)
                   (lambda (items &rest _) (setq captured items) nil)))
          (write-region "" nil (expand-file-name "a.en.srt" dir))
          (elff-add-input cmd "{dir}/{base}.en.srt"
                          (elff-inputs-test--media "probe-cover.json" "/x" 1))
          (elff--run-batch (make-elff-session :cmd cmd :files (list a b)))
          (should (plist-get (nth 0 captured) :argv))
          (should (member (expand-file-name "a.en.srt" dir)
                          (plist-get (nth 0 captured) :argv)))
          (should (equal (plist-get (nth 1 captured) :skip)
                         (format "The file %s does not exist"
                                 (expand-file-name "b.en.srt" dir)))))
      (delete-directory dir t))))

;;;; Image inputs

(defun elff-inputs-test--image-cmd ()
  "Return a command with the main file and an image input 1."
  (let ((cmd (elff-inputs-test--cmd)))
    (elff-add-input cmd "/d/pic.png"
                    (elff-inputs-test--media "probe-image.json" "/d/pic.png" 1))
    cmd))

(defun elff-inputs-test--image-media-list ()
  "Return the media list for the command of `elff-inputs-test--image-cmd'."
  (list (elff-inputs-test--media "probe-multi.json" "/d/ep1.mkv")
        (elff-inputs-test--media "probe-image.json" "/d/pic.png" 1)))

(defun elff-inputs-test--image-drop (cmd)
  "Return the drop value of the entry 1:v:0 of CMD."
  (plist-get (cl-find "1:v:0" (elff-cmd-entries cmd)
                      :key (lambda (e) (plist-get e :source)) :test #'equal)
             :drop))

(ert-deftest elff-inputs-image-starts-dropped ()
  (let ((cmd (elff-inputs-test--image-cmd)))
    (should (eq (elff-inputs-test--image-drop cmd) t))
    (should-not (member "1:v:0" (elff-test-kept-sources cmd)))))

(ert-deftest elff-inputs-image-kept-by-hand-renders ()
  "A kept image entry without a graph step stays in the output."
  (let ((cmd (elff-inputs-test--image-cmd)))
    (elff-entry-set cmd 5 :drop nil)
    (should (member "1:v:0" (elff-test-kept-sources cmd)))
    (should (member "1:v:0" (elff-render cmd "ffmpeg")))))

(ert-deftest elff-inputs-image-read-by-graph-is-dropped ()
  "A graph step that reads an image input drops its entry."
  (elff-test-with-caps
    (let ((cmd (elff-inputs-test--image-cmd))
          (media-list (elff-inputs-test--image-media-list)))
      (elff-entry-set cmd 5 :drop nil)
      (elff-graph-add cmd media-list "overlay" nil '("0:v:0" "1:v:0"))
      (should (equal (elff-inputs-test--image-drop cmd)
                     "Used by the filter graph."))
      (should-not (member "1:v:0" (elff-test-kept-sources cmd)))
      (should-not (member "1:v:0" (elff-render cmd "ffmpeg")))
      (elff-graph-remove cmd 0 media-list)
      (should (eq (elff-inputs-test--image-drop cmd) t)))))

(provide 'elff-inputs-test)
;;; elff-inputs-test.el ends here
