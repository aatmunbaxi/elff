;;; elff-tasks-test.el --- Tests for command rules  -*- lexical-binding: t; -*-

;;; Commentary:

;; These tests check how a new command starts, and how the setters, the
;; container fit, and the conflict rules change a command.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'elff-test-helper)
(require 'elff-tasks)
(require 'elff-render)

(defun elff-tasks-test--media (&optional fixture file)
  "Return the media from FIXTURE for FILE.
The defaults are the movie fixture and the file /v/m.mkv."
  (elff-probe-parse (elff-test-read-fixture (or fixture "probe-movie.json"))
                    (or file "/v/m.mkv")))
(defun elff-tasks-test--multi ()
  "Return the media of the multi-stream fixture for /m.mkv."
  (elff-tasks-test--media "probe-multi.json" "/m.mkv"))
(defun elff-tasks-test--out (cmd)
  "Return the first output of CMD."
  (car (elff-cmd-outputs cmd)))
(defun elff-tasks-test--in (cmd)
  "Return the first input of CMD."
  (car (elff-cmd-inputs cmd)))
(defun elff-tasks-test--entry (cmd index)
  "Return the entry INDEX of CMD."
  (nth index (elff-cmd-entries cmd)))

(defmacro elff-tasks-test--with-muxers (&rest body)
  "Run BODY with the muxer and encoder data from the fixtures."
  (declare (indent 0))
  `(cl-letf (((symbol-function 'elff-caps-muxer)
              (lambda (name)
                (let ((file (elff-test-fixture (format "muxer-%s.txt" name))))
                  (and (file-exists-p file)
                       (elff-caps-parse-muxer-help
                        (elff-test-read-fixture (format "muxer-%s.txt" name)))))))
             ((symbol-function 'elff-caps-encoders)
              (lambda () (elff-caps-parse-encoders
                          (elff-test-read-fixture "encoders.txt")))))
     ,@body))

;;;; New commands

(ert-deftest elff-tasks-cmd-new-keeps-all ()
  (let* ((cmd (elff-cmd-new (elff-tasks-test--multi)))
         (entries (elff-cmd-entries cmd)))
    (should (= (length entries) 5))
    (should-not (cl-some (lambda (e) (plist-get e :drop)) entries))
    (should (equal (elff-output-file (elff-tasks-test--out cmd)) "{base}-convert.mkv"))
    (should (equal (elff-cmd-global cmd)
                   '(("hide_banner") ("nostats") ("progress" . "pipe:1") ("n"))))
    (should (eq (elff-input-kind (elff-tasks-test--in cmd)) 'main))
    (should (equal (elff-input-file (elff-tasks-test--in cmd)) ""))))

(ert-deftest elff-tasks-cmd-new-fits-input-container ()
  "A new command drops the streams that the container of the input cannot hold."
  (elff-tasks-test--with-muxers
    (let* ((media (elff-tasks-test--media "probe-multi.json" "/m.mp4"))
           (cmd (elff-cmd-new media)))
      (should (equal (elff-output-file (elff-tasks-test--out cmd)) "{base}-convert.mp4"))
      (should (equal (plist-get (elff-tasks-test--entry cmd 4) :drop)
                     "The mp4 format cannot hold attachments."))
      ;; The mp4 muxer has no default subtitle encoder.
      (should (equal (plist-get (elff-tasks-test--entry cmd 3) :drop)
                     "The mp4 format has no default subtitle encoder.")))))

;;;; Container fit

;; Review Focus 2
(ert-deftest elff-streams-container-fit-roundtrip ()
  (let* ((media (elff-tasks-test--multi))
         (cmd (elff-cmd-new media)))
    (elff-set-codec cmd 'subtitle "copy")
    (elff-set-container cmd "mp4" (list media))
    (should (equal (plist-get (elff-tasks-test--entry cmd 3) :drop)
                   "The mp4 format cannot hold subrip."))
    (should (equal (plist-get (elff-tasks-test--entry cmd 4) :drop)
                   "The mp4 format cannot hold attachments."))
    (should-not (plist-get (elff-tasks-test--entry cmd 0) :drop))
    (elff-entry-set cmd 1 :drop t)
    (elff-set-container cmd "mkv" (list media))
    (should-not (plist-get (elff-tasks-test--entry cmd 3) :drop))
    (should-not (plist-get (elff-tasks-test--entry cmd 4) :drop))
    (should (eq (plist-get (elff-tasks-test--entry cmd 1) :drop) t))
    (elff-set-container cmd "mp4" (list media))
    (should (eq (plist-get (elff-tasks-test--entry cmd 1) :drop) t))
    (should (stringp (plist-get (elff-tasks-test--entry cmd 3) :drop)))))

(ert-deftest elff-tasks-fit-keeps-graph-drops ()
  (let* ((media (elff-tasks-test--multi))
         (cmd (elff-cmd-new media)))
    (elff-entry-set cmd 1 :drop "Used by the filter graph.")
    (elff-set-container cmd "mp4" (list media))
    (elff-set-container cmd "mkv" (list media))
    (should (equal (plist-get (elff-tasks-test--entry cmd 1) :drop)
                   "Used by the filter graph."))))

(ert-deftest elff-tasks-fit-image-subtitles ()
  (let* ((media (elff-tasks-test--media "probe-pgs.json"))
         (cmd (elff-cmd-new media)))
    (should-not (plist-get (elff-tasks-test--entry cmd 2) :drop))
    (elff-set-container cmd "mp4" (list media))
    (should (equal (plist-get (elff-tasks-test--entry cmd 2) :drop)
                   "The mp4 format cannot hold image subtitles."))
    (should-not (plist-get (elff-tasks-test--entry cmd 1) :drop))))

(ert-deftest elff-tasks-fit-data-streams ()
  (let* ((media (make-elff-media
                 :file "/v/a.mkv"
                 :streams (list (make-elff-stream :type 'video :type-index 0 :input 0
                                                  :codec "h264")
                                (make-elff-stream :type 'data :type-index 0 :input 0
                                                  :codec "bin_data"))))
         (cmd (elff-cmd-new media)))
    (should (equal (plist-get (elff-tasks-test--entry cmd 1) :drop)
                   "The mkv format cannot hold data streams."))))

;;;; Targets

(ert-deftest elff-tasks-target-codec-and-opt ()
  (let ((cmd (elff-cmd-new (elff-tasks-test--multi))))
    (elff-set-target-codec cmd 'audio "aac")
    (should (equal (elff-target-codec cmd 2) "aac"))
    (elff-set-target-codec cmd 2 "libopus")
    (should (equal (elff-target-codec cmd 2) "libopus"))
    (should (equal (elff-target-codec cmd 1) "aac"))
    (should (equal (elff-target-codec cmd 'audio) "aac"))
    (should-not (elff-target-codec cmd 0))
    (elff-set-target-opt cmd 'audio "b" "128k")
    (elff-set-target-opt cmd 2 "b" "96k")
    (elff-set-target-opt cmd 'video "crf" "22")
    (should (equal (elff-output-opts (elff-tasks-test--out cmd))
                   '(("c:a" . "aac") ("b:a" . "128k") ("crf" . "22"))))
    (should (equal (plist-get (elff-tasks-test--entry cmd 2) :opts)
                   '(("c" . "libopus") ("b" . "96k"))))
    (should-error (elff-set-target-codec cmd 9 "aac") :type 'user-error)))

(ert-deftest elff-tasks-default-encoder ()
  (elff-tasks-test--with-muxers
    (should (equal (elff-default-encoder "matroska" 'audio) "libvorbis"))
    (should (equal (elff-default-encoder "matroska" 'video) "libx264"))
    (should (equal (elff-default-encoder "mp4" 'audio) "aac"))
    (should-not (elff-default-encoder "nosuch" 'audio))))

(ert-deftest elff-tasks-filter-on-copied-entry ()
  (elff-tasks-test--with-muxers
    (let ((cmd (elff-cmd-new (elff-tasks-test--multi)))
          messages)
      (cl-letf (((symbol-function 'message)
                 (lambda (fmt &rest args) (push (apply #'format fmt args) messages))))
        (elff-set-codec cmd 'audio "copy")
        (elff-set-target-chain cmd 2 '(("volume" ("volume" . "2")))))
      (should (equal (elff-opt-get (plist-get (elff-tasks-test--entry cmd 2) :opts) "c")
                     "libvorbis"))
      (should (equal messages
                     '("Filters need encoding.  The audio encoder is now the default of the container")))
      (should (equal (elff-opt-get (elff-output-opts (elff-tasks-test--out cmd)) "c:a")
                     "copy"))
      (should (equal (elff-target-chain cmd 2) '(("volume" ("volume" . "2")))))
      (let ((err (should-error (elff-set-target-codec cmd 2 "copy") :type 'user-error)))
        (should (equal (cadr err)
                       "Filters need encoding.  Select a audio encoder, not copy")))
      (should (equal (elff-target-codec cmd 2) "libvorbis")))))

(ert-deftest elff-tasks-fast-trim-refuses-per-stream ()
  (let ((cmd (elff-cmd-new (elff-tasks-test--multi))))
    (elff-set-trim cmd "10" "20" 'fast)
    (should-error (elff-set-target-codec cmd 1 "libopus") :type 'user-error)
    (should-error (elff-set-target-chain cmd 1 '(("volume" ("volume" . "2"))))
                  :type 'user-error)
    (should-not (plist-get (elff-tasks-test--entry cmd 1) :opts))
    (should-not (plist-get (elff-tasks-test--entry cmd 1) :filters))
    ;; An entry with its own encoder refuses fast trim.
    (elff-set-trim cmd "10" "20" 'accurate)
    (elff-set-target-codec cmd 1 "libopus")
    (should-error (elff-set-trim cmd "10" "20" 'fast) :type 'user-error)))

(ert-deftest elff-tasks-scale-target ()
  (let ((cmd (elff-cmd-new (elff-tasks-test--multi))))
    (elff-set-scale cmd 0 "-2" "720")
    (should (equal (plist-get (elff-tasks-test--entry cmd 0) :filters)
                   '(("scale" ("w" . "-2") ("h" . "720")))))
    (should-not (elff-output-vfilters (elff-tasks-test--out cmd)))
    (elff-set-scale cmd 'video "-2" "480")
    (should (equal (elff-output-vfilters (elff-tasks-test--out cmd))
                   '(("scale" ("w" . "-2") ("h" . "480")))))
    (should (equal (plist-get (elff-tasks-test--entry cmd 0) :filters)
                   '(("scale" ("w" . "-2") ("h" . "720")))))
    (should-not (elff-target-chain cmd 'subtitle))
    (should-error (elff-set-target-chain cmd 'subtitle '(("hflip"))) :type 'user-error)))

(ert-deftest elff-tasks-cover-skips-default-chain ()
  "A cover entry copies its stream.  The default video chain skips it."
  (let* ((media (elff-tasks-test--media "probe-cover.json" "/v/c.mka"))
         (cmd (elff-cmd-new media)))
    (elff-set-scale cmd 'video "-2" "720")
    (elff-set-target-chain cmd 'video '(("hflip")))
    (should (equal (elff-target-chain cmd 'video) '(("hflip"))))
    (let ((argv (elff-render cmd "ffmpeg")))
      (should-not (member "-vf" argv))
      (should-not (cl-some (lambda (a) (string-prefix-p "-filter:" a)) argv)))))

(ert-deftest elff-tasks-type-rules-need-default-entry ()
  "The type copy rules apply only if a kept entry uses the type default."
  ;; Every audio entry is dropped.
  (let ((cmd (elff-cmd-new (elff-tasks-test--multi))))
    (elff-set-target-chain cmd 'audio '(("volume" ("volume" . "2"))))
    (elff-entry-set cmd 1 :drop t)
    (elff-entry-set cmd 2 :drop t)
    (elff-set-codec cmd 'audio "copy")
    (should (equal (elff-target-codec cmd 'audio) "copy")))
  ;; Every video entry has its own encoder.
  (let ((cmd (elff-cmd-new (elff-tasks-test--multi))))
    (elff-set-target-codec cmd 0 "libx264")
    (elff-set-codec cmd 'video "copy")
    (elff-set-scale cmd 'video "-2" "720")
    (should (equal (elff-target-codec cmd 'video) "copy"))
    ;; Entry 0 then uses the copy default with the scale filter.
    (let ((err (should-error (elff-set-target-codec cmd 0 nil) :type 'user-error)))
      (should (equal (cadr err)
                     "The video copy option cannot scale the video.  Select a video encoder")))
    (should (equal (elff-target-codec cmd 0) "libx264"))))

(ert-deftest elff-tasks-chain-on-graph-entry ()
  (let ((cmd (elff-cmd-new (elff-tasks-test--multi))))
    (elff--entries-put cmd (append (elff-cmd-entries cmd)
                                   (list (elff-entry-new "[v1]"))))
    (let ((err (should-error (elff-set-target-chain cmd 5 '(("hflip")))
                             :type 'user-error)))
      (should (equal (cadr err)
                     "This stream comes from the filter graph.  Change its filters in the graph menu")))))

;;;; Setters

(ert-deftest elff-tasks-trim-modes ()
  (let ((cmd (elff-cmd-new (elff-tasks-test--media))))
    (elff-set-trim cmd "1:30" "2:00" 'fast)
    (should (equal (elff-input-opts (elff-tasks-test--in cmd)) '(("ss" . "1:30") ("to" . "2:00"))))
    (should (elff-opt-has-p (elff-output-opts (elff-tasks-test--out cmd)) "c"))
    (elff-set-trim cmd "1:30" "2:00" 'accurate)
    (should-not (elff-opt-has-p (elff-output-opts (elff-tasks-test--out cmd)) "c"))))

(ert-deftest elff-tasks-conflicts ()
  (let ((cmd (elff-cmd-new (elff-tasks-test--media))))
    (elff-set-scale cmd 'video "-2" "720")
    (should (equal (elff-output-vfilters (elff-tasks-test--out cmd))
                   '(("scale" ("w" . "-2") ("h" . "720")))))
    (should-error (elff-set-trim cmd "10" "20" 'fast) :type 'user-error)
    (should-error (elff-set-codec cmd 'video "copy") :type 'user-error)
    (elff-set-scale cmd 'video nil nil)
    (should (null (elff-output-vfilters (elff-tasks-test--out cmd))))))

(ert-deftest elff-tasks-refused-setter-keeps-command ()
  (let ((cmd (elff-cmd-new (elff-tasks-test--media))))
    (elff-set-scale cmd 'video "-2" "720")
    (ignore-errors (elff-set-trim cmd "10" "20" 'fast))
    (ignore-errors (elff-set-codec cmd 'video "copy"))
    (should (null (elff-input-opts (elff-tasks-test--in cmd))))
    (should (null (elff-output-opts (elff-tasks-test--out cmd))))
    (elff-set-scale cmd 'video nil nil)
    (elff-set-codec cmd 'video "copy")
    (should-error (elff-set-scale cmd 'video "-2" "720") :type 'user-error)
    (should (null (elff-output-vfilters (elff-tasks-test--out cmd))))))

;; Review Focus 4
(ert-deftest elff-tasks-timestamps ()
  (dolist (ok '("90" "1.5" "500ms" "1:30" "00:01:30.5" "1:02:03"))
    (should (elff-timestamp-valid-p ok)))
  (dolist (bad '("" "1m30" "abc" "1:3" "-5"))
    (should-not (elff-timestamp-valid-p bad)))
  (should (= (elff-timestamp-seconds "1:30") 90.0))
  (should (= (elff-timestamp-seconds "500ms") 0.5))
  (let ((cmd (elff-cmd-new (elff-tasks-test--media))))
    (should-error (elff-set-trim cmd "1m30" nil 'accurate) :type 'user-error)
    (should-error (elff-set-trim cmd "2:00" "1:00" 'accurate) :type 'user-error)))

(ert-deftest elff-tasks-overwrite ()
  (let ((cmd (elff-cmd-new (elff-tasks-test--media))))
    (elff-set-overwrite cmd t)
    (should (elff-opt-has-p (elff-cmd-global cmd) "y"))
    (should-not (elff-opt-has-p (elff-cmd-global cmd) "n"))))

;;;; Warnings

(ert-deftest elff-tasks-warnings ()
  (cl-letf (((symbol-function 'elff-caps-encoder-codec)
             (lambda (n) (cdr (assoc n '(("aac" . "aac") ("libopus" . "opus")))))))
    (let* ((media (elff-tasks-test--media))
           (cmd (elff-cmd-new media)))
      (elff-set-container cmd "webm" (list media))
      (elff-set-codec cmd 'audio "aac")
      (should (equal (elff-cmd-warnings cmd) '("The webm format cannot hold aac audio.")))
      (elff-set-codec cmd 'audio "libopus")
      (should (null (elff-cmd-warnings cmd)))
      ;; An entry with its own encoder gets the check too.
      (elff-set-target-codec cmd 1 "aac")
      (should (equal (elff-cmd-warnings cmd) '("The webm format cannot hold aac audio."))))))

(ert-deftest elff-tasks-warnings-skip-dropped-entries ()
  "A codec for a stream type that the output drops gets no warning."
  (cl-letf (((symbol-function 'elff-caps-encoder-codec)
             (lambda (n) (cdr (assoc n '(("libx264" . "h264") ("aac" . "aac")))))))
    (let* ((media (elff-tasks-test--media))
           (cmd (elff-cmd-new media)))
      (elff-set-codec cmd 'video "libx264")
      (elff-set-container cmd "m4a" (list media))
      (should (equal (elff-cmd-warnings cmd) '("The m4a format cannot hold h264 video.")))
      (elff-entry-set cmd 0 :drop t)
      (should (null (elff-cmd-warnings cmd))))))

(ert-deftest elff-tasks-warnings-user-kept-stream ()
  (let* ((media (elff-tasks-test--multi))
         (cmd (elff-cmd-new media)))
    (elff-set-container cmd "mp4" (list media))
    (elff-entry-set cmd 4 :drop nil)
    (should (equal (elff-cmd-warnings cmd (list media))
                   '("The mp4 format cannot hold stream t:0.")))
    (should (null (elff-cmd-warnings cmd)))))

(ert-deftest elff-tasks-fast-trim-refuses-video-codec ()
  (let ((cmd (elff-cmd-new (elff-tasks-test--media))))
    (elff-set-trim cmd "10" "20" 'fast)
    (should-error (elff-set-codec cmd 'video "libx264") :type 'user-error)
    (should-not (elff-opt-has-p
                 (elff-output-opts (elff-tasks-test--out cmd)) "c:v"))
    (elff-set-codec cmd 'video "copy")
    (elff-set-codec cmd 'video nil)
    (elff-set-trim cmd "10" "20" 'accurate)
    (elff-set-codec cmd 'video "libx264")
    (should-error (elff-set-trim cmd "10" "20" 'fast) :type 'user-error)))

(ert-deftest elff-tasks-timestamp-ranges ()
  (dolist (bad '("1:75" "90:00" "1:02:75" "0:61:00" "1:60"))
    (should-not (elff-timestamp-valid-p bad)))
  (dolist (ok '("59:59" "100:59:59" "0:00:00.5" "1:30"))
    (should (elff-timestamp-valid-p ok))))

;;;; Chains

(ert-deftest elff-tasks-chain-candidates ()
  (cl-letf (((symbol-function 'elff-caps-filters)
             (lambda () (elff-caps-parse-filters (elff-test-read-fixture "filters.txt")))))
    (should (= (length (elff-chain-candidates 'video)) 269))
    (should (= (length (elff-chain-candidates 'audio)) 107))
    (should (member "crop" (elff-chain-candidates 'video)))
    (should-not (member "overlay" (elff-chain-candidates 'video)))
    (should-not (member "volume" (elff-chain-candidates 'video)))))

(ert-deftest elff-tasks-chain-copy-conflicts ()
  (cl-letf (((symbol-function 'message) #'ignore))
    (let ((cmd (elff-cmd-new (elff-tasks-test--media))))
      (elff-set-codec cmd 'audio "copy")
      (elff-set-target-chain cmd 'audio '(("volume" ("volume" . "2"))))
      (should-not (elff-opt-get (elff-output-opts (elff-tasks-test--out cmd)) "c:a"))
      (should-error (elff-set-codec cmd 'audio "copy") :type 'user-error)))
  (let ((trim (elff-cmd-new (elff-tasks-test--media))))
    (elff-set-trim trim "1" "2" 'fast)
    (should-error (elff-set-target-chain trim 'video '(("hflip"))) :type 'user-error)))

(ert-deftest elff-tasks-scale-keeps-position ()
  (let ((cmd (elff-cmd-new (elff-tasks-test--media))))
    (elff-set-target-chain cmd 'video '(("scale" ("w" . "-2") ("h" . "720")) ("hflip")))
    (elff-set-scale cmd 'video "-2" "480")
    (should (equal (mapcar #'car (elff-target-chain cmd 'video)) '("scale" "hflip")))))

(ert-deftest elff-tasks-chain-with-graph ()
  (let ((cmd (elff-cmd-new (elff-tasks-test--media))))
    (setf (elff-cmd-graph cmd)
          (list (make-elff-chain :in '("0:v:0") :out '("v1") :filters '(("hflip")))))
    (elff-set-target-chain cmd 'video '(("vflip")))
    (elff-set-scale cmd 'video "-2" "720")
    (should (equal (mapcar #'car (elff-target-chain cmd 'video)) '("vflip" "scale")))))

(ert-deftest elff-tasks-file-metadata-setters ()
  (let ((cmd (elff-cmd-new (elff-tasks-test--multi))))
    (should (eq (elff-set-file-tag cmd "title" "A") cmd))
    (elff-set-file-tag cmd "artist" "B")
    (elff-set-file-tag cmd "title" "C")
    (should (equal (elff-output-tags (elff-tasks-test--out cmd))
                   '(("title" . "C") ("artist" . "B"))))
    (elff-set-file-tag cmd "title" nil)
    (should (equal (elff-output-tags (elff-tasks-test--out cmd))
                   '(("artist" . "B"))))
    (elff-set-strip cmd t)
    (should (elff-output-strip (elff-tasks-test--out cmd)))
    (elff-set-chapters cmd 'drop)
    (should (eq (elff-output-chapters (elff-tasks-test--out cmd)) 'drop))
    (should-error (elff-set-chapters cmd 'other) :type 'user-error)))


;;;; Default encoder of the container

(ert-deftest elff-tasks-fit-no-default-encoder ()
  "A kept entry with no encoder needs a default encoder of its type."
  (elff-tasks-test--with-muxers
    (let* ((media (elff-tasks-test--multi))
           (cmd (elff-cmd-new media)))
      (elff-set-container cmd "mp4" (list media))
      (should (equal (plist-get (elff-tasks-test--entry cmd 3) :drop)
                     "The mp4 format has no default subtitle encoder."))
      (should-not (plist-get (elff-tasks-test--entry cmd 0) :drop))
      (elff-set-codec cmd 'subtitle "mov_text")
      (elff-fit-entries cmd (list media))
      (should-not (plist-get (elff-tasks-test--entry cmd 3) :drop))
      (elff-set-container cmd "mkv" (list media))
      (elff-set-codec cmd 'subtitle nil)
      (elff-set-container cmd "opus" (list media))
      (should (equal (plist-get (elff-tasks-test--entry cmd 0) :drop)
                     "The opus format has no default video encoder."))
      (should-not (plist-get (elff-tasks-test--entry cmd 1) :drop)))))

(ert-deftest elff-tasks-apply-fits-extra-streams ()
  "Apply fits the extra streams of a file to the container."
  (elff-tasks-test--with-muxers
    (let* ((media (elff-tasks-test--media "probe-multi.json" "/m.mkv"))
           (font (make-elff-stream :type 'attachment :type-index 1 :input 0
                                   :codec "ttf"))
           (media (progn (setf (elff-media-streams media)
                               (append (elff-media-streams media) (list font)))
                         media))
           (tpl (elff-cmd-from-plist
                 '(:inputs ((:file nil :kind main))
                   :outputs ((:file "{base}-x.mp4"
                              :streams ((:source "0:v:0") (:source "0:t:0")))))))
           (cmd (elff-apply tpl "/m.mkv" nil (list media))))
      (should (member "0:t:1" (mapcar (lambda (e) (plist-get e :source))
                                      (elff-cmd-entries cmd))))
      (should-not (member "0:t:1" (elff-test-kept-sources cmd)))
      (should-not (member "0:t:0" (elff-test-kept-sources cmd)))
      (should-not (member "0:t:1" (elff-render cmd "ffmpeg"))))))

(provide 'elff-tasks-test)
;;; elff-tasks-test.el ends here
