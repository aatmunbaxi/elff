;;; elff-render-test.el --- Tests for the renderer  -*- lexical-binding: t; -*-

;;; Commentary:

;; These tests check how a command becomes an argument list.

;;; Code:

(require 'ert)
(require 'elff-render)
(require 'elff-test-helper)
(require 'elff-probe)
(require 'elff-streams)

(defun elff-render-test--cmd ()
  "Return a sample command for the tests."
  (elff-cmd-from-plist
   '(:global (("hide_banner") ("n"))
     :inputs ((:file "a.mkv" :opts (("ss" . "10"))))
     :outputs ((:file "/tmp/out.mp4" :maps ("0:v:0") :opts (("c:v" . "libx264"))
                :vfilters (("scale" ("w" . "-2") ("h" . "720")))
                :extra ("-movflags" "+faststart"))))))

(ert-deftest elff-render-order ()
  (should (equal (elff-render (elff-render-test--cmd) "ffmpeg")
                 '("ffmpeg" "-hide_banner" "-n" "-ss" "10" "-i" "a.mkv"
                   "-map" "0:v:0" "-c:v" "libx264" "-vf" "scale=w=-2:h=720"
                   "-movflags" "+faststart" "/tmp/out.mp4"))))

(ert-deftest elff-render-entries-maps ()
  "Each kept entry gives one -map in order.  No entry gives no -map."
  (let ((cmd (elff-cmd-from-plist
              '(:inputs ((:file "a.mkv"))
                :outputs ((:file "o.mkv"
                           :streams ((:source "0:a:1") (:source "0:v:0" :drop t)
                                     (:source "0:v:0" :drop "auto") (:source "[v1]"))))))))
    (should (equal (elff-render cmd "ffmpeg")
                   '("ffmpeg" "-i" "a.mkv" "-map" "0:a:1" "-map" "[v1]" "o.mkv"))))
  (let ((cmd (elff-cmd-from-plist
              '(:inputs ((:file "a.mkv")) :outputs ((:file "o.mkv" :streams nil))))))
    (should (equal (elff-render cmd "ffmpeg") '("ffmpeg" "-i" "a.mkv" "o.mkv")))))

(defun elff-render-test--multi-cmd ()
  "Return a command with one entry for each stream of the multi fixture.
The output is \"/o.mkv\"."
  (make-elff-cmd
   :inputs (list (make-elff-input :file "/v/m.mkv" :kind 'main))
   :outputs (list (make-elff-output
                   :file "/o.mkv"
                   :streams (elff-entries-for-media
                             (elff-probe-parse
                              (elff-test-read-fixture "probe-multi.json")
                              "/v/m.mkv" 0))))))

(defun elff-render-test--out-args (cmd)
  "Return the arguments of CMD after the last input file."
  (let ((argv (elff-render cmd "ffmpeg"))
        (rest nil))
    (while argv
      (when (equal (car argv) "-i")
        (setq rest (cddr argv)))
      (setq argv (cdr argv)))
    rest))

(defconst elff-render-test--maps
  '("-map" "0:v:0" "-map" "0:a:0" "-map" "0:a:1" "-map" "0:s:0" "-map" "0:t:0")
  "The maps of the multi fixture command.")

(ert-deftest elff-render-per-stream-codecs ()
  (let ((cmd (elff-render-test--multi-cmd)))
    (setf (elff-output-opts (car (elff-cmd-outputs cmd))) '(("c:v" . "copy")))
    (elff-entry-set cmd 1 :opts '("c" . "libmp3lame"))
    (elff-entry-set cmd 1 :opts '("b" . "192k"))
    (elff-entry-set cmd 2 :opts '("c" . "libopus"))
    (elff-entry-set cmd 2 :opts '("b" . "128k"))
    (should (equal (elff-render-test--out-args cmd)
                   (append elff-render-test--maps
                           '("-c:v" "copy"
                             "-c:a:0" "libmp3lame" "-b:a:0" "192k"
                             "-c:a:1" "libopus" "-b:a:1" "128k"
                             "/o.mkv"))))))

(ert-deftest elff-render-dispositions-and-tags ()
  (let ((cmd (elff-render-test--multi-cmd)))
    (elff-entry-set-default cmd 2 t)
    (elff-entry-set cmd 2 :tags '("language" . "jpn"))
    (should (equal (elff-render-test--out-args cmd)
                   (append elff-render-test--maps
                           '("-metadata:s:a:1" "language=jpn"
                             "-disposition:a:1" "default"
                             "-disposition:a:0" "0"
                             "/o.mkv"))))
    ;; Both words join with a plus sign.
    (elff-entry-set-forced cmd 2 t)
    (should (member "default+forced" (elff-render-test--out-args cmd)))))

(ert-deftest elff-render-filters-rule ()
  (let ((cmd (elff-render-test--multi-cmd)))
    (setf (elff-output-afilters (car (elff-cmd-outputs cmd))) '(("loudnorm")))
    (should (equal (elff-render-test--out-args cmd)
                   (append elff-render-test--maps '("-af" "loudnorm" "/o.mkv"))))
    (elff-entry-set cmd 1 :filters '(("volume" ("volume" . "1.5"))))
    (let ((args (elff-render-test--out-args cmd)))
      (should (equal args
                     (append elff-render-test--maps
                             '("-filter:a:0" "volume=volume=1.5"
                               "-filter:a:1" "loudnorm" "/o.mkv"))))
      (should-not (member "-af" args))))
  ;; A stream from the graph has no chain.  The other streams of the
  ;; type get the default chain.
  (let ((cmd (elff-cmd-from-plist
              '(:inputs ((:file "a.mkv"))
                :outputs ((:file "o.mkv" :afilters (("loudnorm"))
                           :streams ((:source "0:v:0") (:source "[a1]")
                                     (:source "0:a:1"))))))))
    (should (equal (elff-render-test--out-args cmd)
                   '("-map" "0:v:0" "-map" "[a1]" "-map" "0:a:1"
                     "-filter:a:1" "loudnorm" "o.mkv")))))
(ert-deftest elff-render-filters-skip-copied-entry ()
  "An entry that copies its stream gets no default chain."
  (let ((cmd (elff-cmd-from-plist
              '(:inputs ((:file "a.mkv"))
                :outputs ((:file "o.mkv" :vfilters (("hflip"))
                           :streams ((:source "0:v:0")
                                     (:source "0:v:1" :opts (("c" . "copy"))))))))))
    (should (equal (elff-render-test--out-args cmd)
                   '("-map" "0:v:0" "-map" "0:v:1"
                     "-filter:v:0" "hflip" "-c:v:1" "copy" "o.mkv")))))

(ert-deftest elff-render-filter-escaping ()
  (should (equal (elff-render-filter '("drawtext" ("text" . "a:b,c")))
                 "drawtext=text=a\\\\:b\\,c"))
  (should (equal (elff-render-filter '("scale" (nil . "1280") (nil . "720")))
                 "scale=1280:720"))
  (should (equal (elff-render-filter '("hflip")) "hflip")))

(ert-deftest elff-render-graph ()
  (should (equal (elff-render-graph
                  (list (make-elff-chain :in '("0:v") :out '("v")
                                                     :filters '(("scale" ("w" . "-2") ("h" . "720"))))))
                 "[0:v]scale=w=-2:h=720[v]")))

;; Review Focus 1
(ert-deftest elff-render-leading-dash-output ()
  (let ((cmd (elff-cmd-from-plist '(:inputs ((:file "a.mkv")) :outputs ((:file "-x.mp4"))))))
    (should (equal (car (last (elff-render cmd "ffmpeg"))) "./-x.mp4"))))

(ert-deftest elff-render-display-round-trips ()
  (let ((argv '("ffmpeg" "-i" "my file's $HOME.mkv" "-c:v" "copy" "out [1].mp4")))
    (should (equal (split-string-shell-command (elff-render-display argv)) argv))))

(ert-deftest elff-render-display-readable ()
  (should (equal (elff-render-display
                  '("ffmpeg" "-progress" "pipe:1" "-vf" "scale=w=-2:h=720" "my file.mkv" "it's"))
                 "ffmpeg -progress pipe:1 -vf scale=w=-2:h=720 'my file.mkv' 'it'\\''s'"))
  (should (equal (elff-render-display '("")) "''")))

(ert-deftest elff-render-display-runs-in-shell ()
  (skip-unless (executable-find "sh"))
  (let ((argv '("printf" "%s|" "my file's $HOME.mkv" "a\\b" "{x,y}" "*" "")))
    (should (equal (shell-command-to-string
                    (concat "sh -c " (shell-quote-argument
                                      (elff-render-display argv))))
                   "my file's $HOME.mkv|a\\b|{x,y}|*||"))))

(defconst elff-render-test--long-argv
  '("ffmpeg" "-hide_banner" "-y" "-ss" "-2" "-i" "my file's $HOME.mkv"
    "-filter_complex" "[0:v]scale=w=1280:h=-2,fps=30[v];[0:a]volume=2[a]"
    "-map" "[v]" "-map" "[a]" "-c:v" "libx264" "-crf" "20" "-an" "out [1].mp4")
  "A long argument list for the wrap tests.")

(defun elff-render-test--sh-split (text)
  "Return the argument list that sh reads from the command TEXT.
The first argument of TEXT is replaced, so the result has the other
arguments only.  `split-string-shell-command' does not know line
continuations, so the tests use a real shell."
  (let ((out (shell-command-to-string
              (concat "sh -c "
                      (shell-quote-argument
                       (concat "printf '%s\\0' "
                               (substring text (string-search " " text))))))))
    (butlast (split-string out "\0"))))

(ert-deftest elff-render-wrap-round-trips ()
  (skip-unless (executable-find "sh"))
  (dolist (width '(1 20 40 80 1000))
    (let ((text (elff-render-wrap elff-render-test--long-argv width)))
      (should (equal (elff-render-test--sh-split text)
                     (cdr elff-render-test--long-argv))))))

(ert-deftest elff-render-wrap-runs-in-shell ()
  (skip-unless (executable-find "sh"))
  (let ((argv '("printf" "%s|" "my file's $HOME.mkv" "-x" "a\\b" "{x,y}" "*" "")))
    (should (equal (shell-command-to-string
                    (concat "sh -c " (shell-quote-argument
                                      (elff-render-wrap argv 10))))
                   "my file's $HOME.mkv|-x|a\\b|{x,y}|*||"))))

(ert-deftest elff-render-wrap-fits-width ()
  "Each line fits the width unless one unit is too long for any line."
  (let ((lines (split-string (elff-render-wrap elff-render-test--long-argv 40) "\n")))
    (should (> (length lines) 1))
    (dolist (line lines)
      (unless (string-match-p "filter_complex" line)
        (should (<= (length line) 40))))
    (should (string-suffix-p " \\" (car lines)))
    (should-not (string-suffix-p "\\" (car (last lines))))
    (should (string-prefix-p "    " (cadr lines)))))

(ert-deftest elff-render-wrap-keeps-option-and-value ()
  (let ((lines (split-string (elff-render-wrap elff-render-test--long-argv 1) " \\\\\n *")))
    (should (member "-ss -2" lines))
    (should (member "-i 'my file'\\''s $HOME.mkv'" lines))
    (should (member "-c:v libx264" lines))
    ;; A flag before another option, or before the output file, is a
    ;; unit alone only when the next argument is an option.
    (should (member "-y" lines))
    (should (member "-an 'out [1].mp4'" lines))))

(ert-deftest elff-render-wrap-short-is-one-line ()
  (let ((argv '("ffmpeg" "-i" "a.mkv" "out.mp4")))
    (should (equal (elff-render-wrap argv 80) (elff-render-display argv))))
  (should (equal (elff-render-wrap nil 80) "")))

(ert-deftest elff-render-escaping-accepted-by-ffmpeg ()
  (skip-unless (and (executable-find "ffmpeg")
                    (string-match-p " drawtext "
                                    (shell-command-to-string "ffmpeg -hide_banner -filters"))))
  (let* ((cmd (elff-cmd-from-plist
               '(:inputs ((:file "color=c=black:s=64x64:d=0.1" :opts (("f" . "lavfi"))))
                 :outputs ((:file "pipe:1" :opts (("f" . "null"))
                            :vfilters (("drawtext" ("text" . "a:b,c's [x];y"))))))))
         (argv (elff-render cmd "ffmpeg")))
    (should (= 0 (apply #'call-process (car argv) nil nil nil (cdr argv))))))

(defun elff-render-test--meta-cmd ()
  "Return a command with one output and one input, for metadata tests."
  (make-elff-cmd
   :inputs (list (make-elff-input :file "" :kind 'main))
   :outputs (list (make-elff-output
                   :file "{base}-x.mkv"
                   :streams (elff-entries-for-media
                             (elff-probe-parse
                              (elff-test-read-fixture "probe-multi.json")
                              "/d/ep1.mkv"))))))

(ert-deftest elff-render-file-metadata ()
  (require 'elff-tasks)
  (require 'elff-apply)
  (let ((cmd (elff-render-test--meta-cmd)))
    (elff-set-file-tag cmd "title" "{base} (remux)")
    (elff-set-strip cmd t)
    (elff-set-chapters cmd 'drop)
    (let ((argv (elff-render (elff-apply cmd "/d/ep1.mkv") "ffmpeg")))
      (should (equal (butlast (last argv 7))
                     '("-map_metadata" "-1" "-map_chapters" "-1"
                       "-metadata" "title=ep1 (remux)"))))))

(ert-deftest elff-render-metadata-input ()
  (require 'elff-tasks)
  (require 'elff-apply)
  (let ((cmd (elff-render-test--meta-cmd)))
    (elff-add-input cmd "{base}.txt"
                    (elff-probe-parse
                     (elff-test-read-fixture "probe-ffmetadata.json")
                     "/d/m.txt" 1))
    (elff-set-strip cmd t)
    (let ((argv (elff-render (elff-apply cmd "/d/ep1.mkv") "ffmpeg")))
      (should (equal (butlast (last argv 5))
                     '("-map_metadata" "1" "-map_chapters" "1")))
      (should-not (member "-1" argv)))))

(provide 'elff-render-test)
;;; elff-render-test.el ends here
