;;; ffmpeg-transient-render-test.el --- Tests for the renderer  -*- lexical-binding: t; -*-

;;; Commentary:

;; These tests check how a command becomes an argument list.

;;; Code:

(require 'ert)
(require 'ffmpeg-transient-render)

(defun ffmpeg-transient-render-test--cmd ()
  "Return a sample command for the tests."
  (ffmpeg-transient-cmd-from-plist
   '(:global (("hide_banner") ("n"))
     :inputs ((:file "a.mkv" :opts (("ss" . "10"))))
     :outputs ((:file "/tmp/out.mp4" :maps ("0:v:0") :opts (("c:v" . "libx264"))
                :vfilters (("scale" ("w" . "-2") ("h" . "720")))
                :extra ("-movflags" "+faststart"))))))

(ert-deftest ffmpeg-transient-render-order ()
  (should (equal (ffmpeg-transient-render (ffmpeg-transient-render-test--cmd) "ffmpeg")
                 '("ffmpeg" "-hide_banner" "-n" "-ss" "10" "-i" "a.mkv"
                   "-map" "0:v:0" "-c:v" "libx264" "-vf" "scale=w=-2:h=720"
                   "-movflags" "+faststart" "/tmp/out.mp4"))))

(ert-deftest ffmpeg-transient-render-filter-escaping ()
  (should (equal (ffmpeg-transient-render-filter '("drawtext" ("text" . "a:b,c")))
                 "drawtext=text=a\\\\:b\\,c"))
  (should (equal (ffmpeg-transient-render-filter '("scale" (nil . "1280") (nil . "720")))
                 "scale=1280:720"))
  (should (equal (ffmpeg-transient-render-filter '("hflip")) "hflip")))

(ert-deftest ffmpeg-transient-render-graph ()
  (should (equal (ffmpeg-transient-render-graph
                  (list (make-ffmpeg-transient-chain :in '("0:v") :out '("v")
                                                     :filters '(("scale" ("w" . "-2") ("h" . "720"))))))
                 "[0:v]scale=w=-2:h=720[v]")))

;; Review Focus 1
(ert-deftest ffmpeg-transient-render-leading-dash-output ()
  (let ((cmd (ffmpeg-transient-cmd-from-plist '(:inputs ((:file "a.mkv")) :outputs ((:file "-x.mp4"))))))
    (should (equal (car (last (ffmpeg-transient-render cmd "ffmpeg"))) "./-x.mp4"))))

(ert-deftest ffmpeg-transient-render-display-round-trips ()
  (let ((argv '("ffmpeg" "-i" "my file's $HOME.mkv" "-c:v" "copy" "out [1].mp4")))
    (should (equal (split-string-shell-command (ffmpeg-transient-render-display argv)) argv))))

(ert-deftest ffmpeg-transient-render-display-readable ()
  (should (equal (ffmpeg-transient-render-display
                  '("ffmpeg" "-progress" "pipe:1" "-vf" "scale=w=-2:h=720" "my file.mkv" "it's"))
                 "ffmpeg -progress pipe:1 -vf scale=w=-2:h=720 'my file.mkv' 'it'\\''s'"))
  (should (equal (ffmpeg-transient-render-display '("")) "''")))

(ert-deftest ffmpeg-transient-render-display-runs-in-shell ()
  (skip-unless (executable-find "sh"))
  (let ((argv '("printf" "%s|" "my file's $HOME.mkv" "a\\b" "{x,y}" "*" "")))
    (should (equal (shell-command-to-string
                    (concat "sh -c " (shell-quote-argument
                                      (ffmpeg-transient-render-display argv))))
                   "my file's $HOME.mkv|a\\b|{x,y}|*||"))))

(ert-deftest ffmpeg-transient-render-escaping-accepted-by-ffmpeg ()
  (skip-unless (and (executable-find "ffmpeg")
                    (string-match-p " drawtext "
                                    (shell-command-to-string "ffmpeg -hide_banner -filters"))))
  (let* ((cmd (ffmpeg-transient-cmd-from-plist
               '(:inputs ((:file "color=c=black:s=64x64:d=0.1" :opts (("f" . "lavfi"))))
                 :outputs ((:file "pipe:1" :opts (("f" . "null"))
                            :vfilters (("drawtext" ("text" . "a:b,c's [x];y"))))))))
         (argv (ffmpeg-transient-render cmd "ffmpeg")))
    (should (= 0 (apply #'call-process (car argv) nil nil nil (cdr argv))))))

(provide 'ffmpeg-transient-render-test)
;;; ffmpeg-transient-render-test.el ends here
