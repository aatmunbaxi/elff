;;; elff-caps-test.el --- Tests for capability discovery  -*- lexical-binding: t; -*-

;;; Commentary:

;; These tests check the parsers for ffmpeg list output and the cache.

;;; Code:

(require 'ert)
(require 'seq)
(require 'cl-lib)
(require 'elff-test-helper)
(require 'elff-caps)

(ert-deftest elff-caps-parse-encoders ()
  (let* ((encs (elff-caps-parse-encoders (elff-test-read-fixture "encoders.txt")))
         (find (lambda (n) (seq-find (lambda (e) (equal (plist-get e :name) n)) encs))))
    (should (equal (plist-get (funcall find "libx264") :codec) "h264"))
    (should (eq (plist-get (funcall find "libx264") :type) 'video))
    (should (equal (plist-get (funcall find "aac") :codec) "aac"))
    (should (eq (plist-get (funcall find "srt") :type) 'subtitle))
    (should (equal (plist-get (funcall find "srt") :codec) "subrip"))
    (should-not (funcall find "Encoders:"))))

(ert-deftest elff-caps-parse-codecs ()
  (let ((codecs (elff-caps-parse-codecs (elff-test-read-fixture "codecs.txt"))))
    (should (plist-get (gethash "h264" codecs) :lossy))
    (should (plist-get (gethash "flac" codecs) :lossless))
    (should (eq (plist-get (gethash "subrip" codecs) :type) 'subtitle))))

(ert-deftest elff-caps-parse-muxers ()
  (let ((names (mapcar (lambda (m) (plist-get m :name))
                       (elff-caps-parse-muxers (elff-test-read-fixture "muxers.txt")))))
    (should (member "mp4" names))
    (should (member "matroska" names))
    (should (member "sup" names))))

(ert-deftest elff-caps-parse-muxer-help ()
  (let ((mp4 (elff-caps-parse-muxer-help (elff-test-read-fixture "muxer-mp4.txt")))
        (mkv (elff-caps-parse-muxer-help (elff-test-read-fixture "muxer-matroska.txt"))))
    (should (equal (plist-get mp4 :extensions) '("mp4")))
    (should (equal (plist-get mp4 :video) "h264"))
    (should (equal (plist-get mp4 :audio) "aac"))
    (should (equal (plist-get mkv :subtitle) "ass"))))

(ert-deftest elff-caps-parse-encoder-help ()
  (let* ((nv (elff-caps-parse-encoder-help (elff-test-read-fixture "encoder-h264_nvenc.txt")))
         (x  (elff-caps-parse-encoder-help (elff-test-read-fixture "encoder-libx264.txt")))
         (opt (lambda (l n) (seq-find (lambda (o) (equal (plist-get o :name) n)) l))))
    (should (equal (plist-get (funcall opt nv "preset") :type) "int"))
    (should (assoc "slow" (plist-get (funcall opt nv "preset") :values)))
    (should (equal (plist-get (funcall opt x "preset") :type) "string"))
    (should (equal (plist-get (funcall opt x "preset") :default) "medium"))
    (should (null (plist-get (funcall opt x "preset") :values)))))

(ert-deftest elff-caps-cache ()
  (let ((calls 0))
    (cl-letf (((symbol-function 'elff-caps--run)
               (lambda (&rest args)
                 (cl-incf calls)
                 (if (member "-version" args) "ffmpeg version 9.0.2\n"
                   (elff-test-read-fixture "encoders.txt"))))
              ((symbol-function 'elff--program) (lambda (_) "/usr/bin/ffmpeg")))
      (elff-caps-refresh)
      (elff-caps-encoders)
      (elff-caps-encoders)
      (should (= calls 2))
      (elff-caps-refresh)
      (elff-caps-encoders)
      (should (= calls 4)))))

;; Review Focus 5
(ert-deftest elff-caps-missing-ffmpeg ()
  (let ((elff-ffmpeg-program "elff-no-such-program"))
    (elff-caps-refresh)
    (should-error (elff-caps-encoders) :type 'user-error)))


(ert-deftest elff-caps-filter-signatures ()
  (should (equal (elff-caps-parse-signature "VV") '(video video)))
  (should (equal (elff-caps-parse-signature "A") '(audio)))
  (should (null (elff-caps-parse-signature "|")))
  (should (eq (elff-caps-parse-signature "N") 'dynamic)))

(ert-deftest elff-caps-parse-filters ()
  (let ((fs (elff-caps-parse-filters
             (elff-test-read-fixture "filters.txt"))))
    (should (= (length fs) 529))   ; the count on the fixture build
    (should (= (cl-count-if (lambda (f) (and (equal (plist-get f :in) '(video))
                                             (equal (plist-get f :out) '(video))))
                            fs)
               269))
    (let ((overlay (cl-find "overlay" fs :key (lambda (f) (plist-get f :name)) :test #'equal)))
      (should (equal (plist-get overlay :in) '(video video)))
      (should (plist-get overlay :timeline))
      (should (equal (plist-get overlay :sig) "VV->V"))
      (should (equal (plist-get overlay :description) "Overlay a video source on top of the input")))
    (let ((amix (cl-find "amix" fs :key (lambda (f) (plist-get f :name)) :test #'equal)))
      (should (eq (plist-get amix :in) 'dynamic))
      (should (equal (plist-get amix :out) '(audio))))))

(ert-deftest elff-caps-parse-filter-help ()
  (let ((h (elff-caps-parse-filter-help
            (elff-test-read-fixture "filter-overlay.txt"))))
    (should (equal (plist-get h :inputs) '(("main" . video) ("overlay" . video))))
    (should (equal (plist-get h :outputs) '(("default" . video))))
    (let ((eof (cl-find "eof_action" (plist-get h :options)
                        :key (lambda (o) (plist-get o :name)) :test #'equal)))
      (should (equal (plist-get eof :default) "repeat"))
      (should (equal (mapcar #'car (plist-get eof :values)) '("repeat" "endall" "pass")))))
  (let ((h (elff-caps-parse-filter-help
            (elff-test-read-fixture "filter-amix.txt"))))
    (should (eq (plist-get h :inputs) 'dynamic)))
  (let* ((h (elff-caps-parse-filter-help
             (elff-test-read-fixture "filter-transpose.txt")))
         (dir (car (plist-get h :options))))
    (should (equal (plist-get dir :name) "dir"))
    (should (equal (list (plist-get dir :min) (plist-get dir :max)) '("0" "7")))))

(provide 'elff-caps-test)
;;; elff-caps-test.el ends here
