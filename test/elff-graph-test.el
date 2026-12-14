;;; elff-graph-test.el --- Tests for the filter graph  -*- lexical-binding: t; -*-

;;; Commentary:

;; These tests check the filter graph model: pads, candidates, steps,
;; stream entries, and warnings.  They use the fixtures for the ffmpeg
;; data.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'elff-test-helper)
(require 'elff-graph)
(require 'elff-render)
(require 'elff-apply)
(require 'elff-menu)

(defun elff-graph-test--media (&optional fixture input)
  "Return the media of FIXTURE for the input number INPUT.
The defaults are the movie fixture and input 0."
  (elff-probe-parse
   (elff-test-read-fixture (or fixture "probe-movie.json")) "/v/m.mkv" input))

(defun elff-graph-test--media-list (&optional fixture)
  "Return a media list with the media of FIXTURE as input 0."
  (list (elff-graph-test--media fixture)))

(defun elff-graph-test--cmd (&optional fixture)
  "Return a new command on the media of FIXTURE.
The default is the movie fixture."
  (elff-cmd-new (elff-graph-test--media fixture)))

(defun elff-graph-test--sources (cmd)
  "Return the sources of all entries of CMD, kept or dropped."
  (mapcar (lambda (e) (plist-get e :source)) (elff-cmd-entries cmd)))

(defun elff-graph-test--maps (cmd)
  "Return the sources of the kept entries of CMD."
  (elff-test-kept-sources cmd))

(defun elff-graph-test--drop (cmd source)
  "Return the drop value of the first entry of CMD with SOURCE."
  (plist-get (cl-find source (elff-cmd-entries cmd)
                      :key (lambda (e) (plist-get e :source)) :test #'equal)
             :drop))

(defun elff-graph-test--labels (pads)
  "Return the labels of PADS."
  (mapcar (lambda (p) (plist-get p :label)) pads))

;;;; Entries from the graph

(ert-deftest elff-graph-output-replaces-source-row ()
  (elff-test-with-caps
    (let* ((media-list (elff-graph-test--media-list "probe-multi.json"))
           (cmd (elff-graph-test--cmd "probe-multi.json")))
      (elff-graph-add cmd media-list "hflip" nil '("0:v:0"))
      (should (equal (elff-graph-test--sources cmd)
                     '("0:v:0" "[v1]" "0:a:0" "0:a:1" "0:s:0" "0:t:0")))
      (should (equal (plist-get (car (elff-cmd-entries cmd)) :drop)
                     "Used by the filter graph."))
      (should (equal (take 4 (member "-map" (elff-render cmd "ffmpeg")))
                     '("-map" "[v1]" "-map" "0:a:0"))))))

(ert-deftest elff-graph-remove-restores-source ()
  (elff-test-with-caps
    (let* ((media-list (elff-graph-test--media-list "probe-multi.json"))
           (cmd (elff-graph-test--cmd "probe-multi.json")))
      (elff-graph-add cmd media-list "volume" nil '("0:a:0"))
      (should (equal (elff-graph-test--sources cmd)
                     '("0:v:0" "0:a:0" "[a1]" "0:a:1" "0:s:0" "0:t:0")))
      (should (equal (plist-get (nth 1 (elff-cmd-entries cmd)) :drop)
                     "Used by the filter graph."))
      (elff-graph-remove cmd 0 media-list)
      (should-not (member "[a1]" (elff-graph-test--sources cmd)))
      (should (equal (elff-graph-test--sources cmd)
                     '("0:v:0" "0:a:0" "0:a:1" "0:s:0" "0:t:0")))
      (should-not (plist-get (nth 1 (elff-cmd-entries cmd)) :drop)))))

(ert-deftest elff-graph-other-type-keeps-source ()
  (elff-test-with-caps
    (let* ((media-list (elff-graph-test--media-list "probe-multi.json"))
           (cmd (elff-graph-test--cmd "probe-multi.json")))
      (elff-graph-add cmd media-list "showwaves" nil '("0:a:0"))
      (should (member "[v1]" (elff-graph-test--sources cmd)))
      (should-not (elff-graph-test--drop cmd "0:a:0")))))

(ert-deftest elff-graph-chain-and-graph-together ()
  (elff-test-with-caps
    (let* ((media-list (elff-graph-test--media-list "probe-multi.json"))
           (cmd (elff-graph-test--cmd "probe-multi.json")))
      (elff-graph-add cmd media-list "hflip" nil '("0:v:0"))
      ;; The entry of 0:a:1 is entry 2 before the graph adds [v1].
      (let ((index (cl-position "0:a:1" (elff-graph-test--sources cmd)
                                :test #'equal)))
        (elff-set-target-chain cmd index '(("volume" ("volume" . "2")))))
      (let ((argv (elff-render cmd "ffmpeg")))
        (should (member "-filter_complex" argv))
        (should (member "-filter:a:1" argv)))
      (let* ((before (elff-cmd-to-plist cmd))
             (err (should-error (elff-set-target-chain cmd 1 '(("vflip")))
                                :type 'user-error)))
        (should (equal (cadr err)
                       "This stream comes from the filter graph.  Change its filters in the graph menu"))
        (should (equal (elff-cmd-to-plist cmd) before))))))

(ert-deftest elff-graph-type-chain-with-graph ()
  (elff-test-with-caps
    (let ((cmd (elff-graph-test--cmd))
          (media-list (elff-graph-test--media-list)))
      (elff-graph-add cmd media-list "hflip" nil '("0:v:0"))
      (elff-set-target-chain cmd 'audio '(("volume" ("volume" . "2"))))
      (elff-set-scale cmd 'video "-2" "720")
      (should (equal (mapcar #'car (elff-target-chain cmd 'video)) '("scale"))))))

(ert-deftest elff-graph-user-drop-stays ()
  (elff-test-with-caps
    (let ((cmd (elff-graph-test--cmd))
          (media-list (elff-graph-test--media-list)))
      (elff-entry-set cmd 0 :drop t)
      (elff-graph-add cmd media-list "hflip" nil '("0:v:0"))
      (should (eq (elff-graph-test--drop cmd "0:v:0") t))
      (elff-graph-remove cmd 0 media-list)
      (should (eq (elff-graph-test--drop cmd "0:v:0") t)))))

;;;; Pads and candidates

(ert-deftest elff-graph-candidates-by-type ()
  (elff-test-with-caps
    (let ((names (elff-graph-candidates
                  (elff-graph-test--cmd)
                  (elff-graph-test--media-list))))
      (dolist (n '("overlay" "amix" "showwaves" "hflip" "volume" "asplit" "testsrc"))
        (should (member n names)))
      (dolist (n '("nullsink" "anullsink" "buffer" "abuffer" "buffersink" "concat"))
        (should-not (member n names))))))

(ert-deftest elff-graph-candidates-filter-pads ()
  (elff-test-with-caps
    (let* ((media (make-elff-media
                   :file "/v/a.wav"
                   :streams (list (make-elff-stream
                                   :type 'audio :type-index 0 :input 0
                                   :codec "pcm_s16le"))))
           (media-list (list media))
           (cmd (elff-cmd-new media)))
      (should-not (member "overlay" (elff-graph-candidates cmd media-list)))
      (should-not (member "hflip" (elff-graph-candidates cmd media-list)))
      (elff-graph-add cmd media-list "showwaves" nil '("0:a:0"))
      (should (member "hflip" (elff-graph-candidates cmd media-list)))
      (should-not (member "overlay" (elff-graph-candidates cmd media-list))))))

(ert-deftest elff-graph-pads-all-inputs ()
  (elff-test-with-caps
    (let ((cmd (elff-graph-test--cmd))
          (media-list (list (elff-graph-test--media)
                            (elff-graph-test--media "probe-multi.json" 1))))
      (should (equal (elff-graph-test--labels (elff-graph-pads cmd media-list))
                     '("0:v:0" "0:a:0" "1:v:0" "1:a:0" "1:a:1")))
      (elff-graph-add cmd media-list "overlay" nil '("0:v:0" "1:v:0"))
      (should (equal (elff-chain-in (car (elff-cmd-graph cmd)))
                     '("0:v:0" "1:v:0")))
      (should (equal (car (elff-graph-test--maps cmd)) "[v1]"))
      (should-error (elff-graph-add cmd media-list "hflip" nil '("2:v:0"))
                    :type 'user-error)
      (should-error (elff-graph-add cmd media-list "hflip" nil '("1:v:1"))
                    :type 'user-error))))

;;;; Steps

(ert-deftest elff-graph-add-and-sync ()
  (elff-test-with-caps
    (let ((cmd (elff-graph-test--cmd))
          (media-list (elff-graph-test--media-list)))
      (should (eq (elff-graph-add cmd media-list "hflip" nil '("0:v:0")) cmd))
      (let ((step (car (elff-cmd-graph cmd))))
        (should (equal (elff-chain-in step) '("0:v:0")))
        (should (equal (elff-chain-out step) '("v1"))))
      (should (equal (elff-graph-test--sources cmd)
                     '("0:v:0" "[v1]" "0:a:0" "0:s:0" "0:s:1")))
      (should (equal (elff-graph-test--maps cmd)
                     '("[v1]" "0:a:0" "0:s:0" "0:s:1")))
      (elff-graph-add cmd media-list "scale" '(("w" . "-2") ("h" . "720")) '("v1"))
      (should (equal (elff-graph-test--sources cmd)
                     '("0:v:0" "[v2]" "0:a:0" "0:s:0" "0:s:1")))
      (should (equal (elff-graph-test--drop cmd "0:v:0") "Used by the filter graph."))
      (should (equal (elff-render-graph (elff-cmd-graph cmd))
                     "[0:v:0]hflip[v1];[v1]scale=w=-2:h=720[v2]"))
      (let ((open (elff-graph-test--labels
                   (elff-graph-open-pads cmd media-list))))
        (should-not (member "v1" open))
        (should (equal open '("0:v:0" "0:a:0" "v2"))))
      (let ((pads (elff-graph-pads cmd media-list)))
        (should (equal (elff-graph-test--labels pads) '("0:v:0" "0:a:0" "v1" "v2")))
        (should (equal (nth 2 pads) '(:label "v1" :type video :source filter
                                      :text "from hflip" :used t)))
        (should (equal (nth 3 pads) '(:label "v2" :type video :source filter
                                      :text "from scale" :used nil)))
        (should (equal (plist-get (car pads) :text) "h264 1280x720"))
        (should (eq (plist-get (car pads) :source) 'input))))))

(ert-deftest elff-graph-add-type-errors ()
  (elff-test-with-caps
    (let ((cmd (elff-graph-test--cmd))
          (media-list (elff-graph-test--media-list)))
      (let ((before (elff-cmd-to-plist cmd)))
        (should-error (elff-graph-add cmd media-list "scale" nil '("0:a:0"))
                      :type 'user-error)
        (should (equal (elff-cmd-to-plist cmd) before)))
      (elff-graph-add cmd media-list "hflip" nil '("0:v:0"))
      (let ((before (elff-cmd-to-plist cmd)))
        (should-error (elff-graph-add cmd media-list "overlay" nil '("v1" "v1"))
                      :type 'user-error)
        (should-error (elff-graph-add cmd media-list "overlay" nil '("0:v:0"))
                      :type 'user-error)
        (should-error (elff-graph-add cmd media-list "hflip" nil '("v9"))
                      :type 'user-error)
        (should-error (elff-graph-add cmd media-list "hflip" nil '("0:v:1"))
                      :type 'user-error)
        (should (equal (elff-cmd-to-plist cmd) before)))
      (elff-graph-add cmd media-list "hflip" nil '("v1"))
      (let ((before (elff-cmd-to-plist cmd)))
        (should-error (elff-graph-add cmd media-list "vflip" nil '("v1"))
                      :type 'user-error)
        (should (equal (elff-cmd-to-plist cmd) before))))))

(ert-deftest elff-graph-dynamic ()
  (elff-test-with-caps
    (let ((cmd (elff-graph-test--cmd))
          (media-list (elff-graph-test--media-list)))
      (should (eq (elff-graph-dynamic-type (elff-caps-filter "amix"))
                  'audio))
      (should (eq (elff-graph-dynamic-type (elff-caps-filter "split"))
                  'video))
      (should (equal (elff-graph-count-option "amix" 'in) "inputs"))
      (should (equal (elff-graph-count-option "asplit" 'out) "outputs"))
      (should-not (elff-graph-count-option "crop" 'in))
      (elff-graph-add cmd media-list "asplit" nil '("0:a:0") 3)
      (let ((step (car (elff-cmd-graph cmd))))
        (should (equal (cdr (car (elff-chain-filters step))) '(("outputs" . "3"))))
        (should (equal (elff-chain-out step) '("a1" "a2" "a3"))))
      (should (equal (elff-graph-test--sources cmd)
                     '("0:v:0" "0:a:0" "[a1]" "[a2]" "[a3]" "0:s:0" "0:s:1")))
      (should-error (elff-graph-add cmd media-list "asplit" nil '("0:a:0"))
                    :type 'user-error)
      (elff-graph-add cmd media-list "amix" nil '("a1" "a2"))
      (let ((step (cadr (elff-cmd-graph cmd))))
        (should (equal (assoc "inputs" (cdr (car (elff-chain-filters step))))
                       '("inputs" . "2")))
        (should (equal (elff-chain-out step) '("a4"))))
      (should (equal (elff-graph-test--maps cmd)
                     '("0:v:0" "[a3]" "[a4]" "0:s:0" "0:s:1")))
      ;; The graph drops its source.  Two graph outputs give no warning.
      (should-not (elff-graph-warnings cmd media-list)))))

(ert-deftest elff-graph-warnings-other-type-step ()
  (elff-test-with-caps
    (let ((cmd (elff-graph-test--cmd "probe-multi.json"))
          (media-list (elff-graph-test--media-list "probe-multi.json")))
      (should-not (elff-graph-warnings cmd media-list))
      (elff-graph-add cmd media-list "hflip" nil '("0:v:0"))
      ;; The two audio tracks of the file give no warning.
      (should-not (elff-graph-warnings cmd media-list)))))

(ert-deftest elff-graph-warnings-source-kept ()
  (elff-test-with-caps
    (let ((cmd (elff-graph-test--cmd))
          (media-list (elff-graph-test--media-list)))
      (elff-graph-add cmd media-list "volume" nil '("0:a:0"))
      (should-not (elff-graph-warnings cmd media-list))
      (elff-entry-set cmd 1 :drop nil)
      (should (equal (elff-graph-test--sources cmd)
                     '("0:v:0" "0:a:0" "[a1]" "0:s:0" "0:s:1")))
      (should (equal (elff-graph-warnings cmd media-list)
                     '("The output gets 2 audio streams."))))))

(ert-deftest elff-graph-remove-refuses-consumed ()
  (elff-test-with-caps
    (let ((cmd (elff-graph-test--cmd))
          (media-list (elff-graph-test--media-list)))
      (elff-graph-add cmd media-list "hflip" nil '("0:v:0"))
      (elff-graph-add cmd media-list "scale" '(("w" . "-2")) '("v1"))
      (let ((before (elff-cmd-to-plist cmd)))
        (should (equal (cadr (should-error (elff-graph-remove cmd 0)
                                           :type 'user-error))
                       "The output v1 of this filter goes to filter 2.  Remove that filter first"))
        (should (equal (cadr (should-error (elff-graph-remove cmd 5)
                                           :type 'user-error))
                       "The filter graph has no filter 6"))
        (should (equal (elff-cmd-to-plist cmd) before)))
      (elff-graph-remove cmd 1 media-list)
      (should (equal (elff-graph-test--sources cmd)
                     '("0:v:0" "[v1]" "0:a:0" "0:s:0" "0:s:1")))
      (should (elff-graph-test--drop cmd "0:v:0"))
      (elff-graph-remove cmd 0 media-list)
      (should (null (elff-cmd-graph cmd)))
      (should (equal (elff-graph-test--maps cmd)
                     '("0:v:0" "0:a:0" "0:s:0" "0:s:1"))))))

(ert-deftest elff-graph-dynamic-outputs-need-count-option ()
  (elff-test-with-caps
    (let ((cmd (elff-graph-test--cmd))
          (media-list (elff-graph-test--media-list)))
      (should-not (elff-graph-count-option "aphasemeter" 'out))
      (let ((names (elff-graph-candidates cmd media-list)))
        (dolist (n '("aphasemeter" "ebur128" "anequalizer"))
          (should-not (member n names)))
        (dolist (n '("split" "asplit"))
          (should (member n names))))
      (let ((before (elff-cmd-to-plist cmd)))
        (should-error (elff-graph-add cmd media-list "aphasemeter" nil '("0:a:0") 2)
                      :type 'user-error)
        (should (equal (elff-cmd-to-plist cmd) before))))))

(ert-deftest elff-graph-set-args ()
  (elff-test-with-caps
    (let ((cmd (elff-graph-test--cmd))
          (media-list (elff-graph-test--media-list)))
      (elff-graph-add cmd media-list "asplit" nil '("0:a:0") 2)
      (elff-graph-set-args cmd 0 '(("outputs" . "5")))
      (should (equal (cdr (car (elff-chain-filters
                                (car (elff-cmd-graph cmd)))))
                     '(("outputs" . "2"))))
      (should (equal (elff-graph-test--maps cmd)
                     '("0:v:0" "[a1]" "[a2]" "0:s:0" "0:s:1"))))))

(ert-deftest elff-graph-copy-rules ()
  (elff-test-with-caps
    (let ((media-list (elff-graph-test--media-list)))
      (let ((cmd (elff-graph-test--cmd)))
        (elff-set-codec cmd 'audio "copy")
        (elff-graph-add cmd media-list "volume" '(("volume" . "2")) '("0:a:0"))
        (should-not (elff-opt-get
                     (elff-output-opts (car (elff-cmd-outputs cmd)))
                     "c:a"))
        (should-error (elff-set-codec cmd 'audio "copy") :type 'user-error))
      (let ((cmd (elff-graph-test--cmd)))
        (elff-set-trim cmd "1" "2" 'fast)
        (let ((before (elff-cmd-to-plist cmd)))
          (should-error (elff-graph-add cmd media-list "hflip" nil '("0:v:0"))
                        :type 'user-error)
          (should (equal (elff-cmd-to-plist cmd) before)))))))

(ert-deftest elff-graph-special-values ()
  (elff-test-with-caps
    (let ((cmd (elff-graph-test--cmd))
          (media-list (elff-graph-test--media-list)))
      (elff-graph-add cmd media-list "drawtext"
                                  '(("text" . "a:b, c's [x];")
                                    ("enable" . "between(t,1,2)"))
                                  '("0:v:0"))
      (let ((argv (elff-render cmd "ffmpeg")))
        (should (equal (cadr (member "-filter_complex" argv))
                       "[0:v:0]drawtext=text=a\\\\:b\\, c\\\\\\'s \\[x\\]\\;:enable=between(t\\,1\\,2)[v1]"))))))

(ert-deftest elff-graph-apply-missing-stream ()
  (elff-test-with-caps
    (let ((cmd (elff-graph-test--cmd))
          (no-audio (make-elff-media
                     :file "/v/b.mkv"
                     :streams (list (make-elff-stream
                                     :type 'video :type-index 0 :input 0
                                     :codec "h264")))))
      (elff-graph-add cmd (elff-graph-test--media-list)
                      "volume" nil '("0:a:0"))
      (should (member "[a1]" (elff-graph-test--maps cmd)))
      (should-error (elff-apply cmd "/v/b.mkv" 1 (list no-audio))
                    :type 'elff-missing-stream)
      (should (elff-apply cmd "/v/m.mkv" 1 (elff-graph-test--media-list))))))

(ert-deftest elff-graph-roundtrip ()
  (elff-test-with-caps
    (let ((cmd (elff-graph-test--cmd))
          (media-list (elff-graph-test--media-list)))
      (elff-graph-add cmd media-list "hflip" nil '("0:v:0"))
      (elff-graph-add cmd media-list "asplit" nil '("0:a:0") 2)
      (let ((back (elff-cmd-from-plist (elff-cmd-to-plist cmd))))
        (should (equal (elff-render back) (elff-render cmd))))
      (should (equal (elff-graph-test--maps cmd)
                     '("[v1]" "[a1]" "[a2]" "0:s:0" "0:s:1"))))))


(provide 'elff-graph-test)
;;; elff-graph-test.el ends here
