;;; elff-streams-test.el --- Tests for stream entries  -*- lexical-binding: t; -*-

;;; Commentary:

;; These tests check the stream entries of an output and the conversion
;; of old command plists.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'elff-test-helper)
(require 'elff-model)
(require 'elff-probe)
(require 'elff-streams)

(defun elff-streams-test--multi ()
  "Return the media of the multi-stream fixture as input 0."
  (elff-probe-parse (elff-test-read-fixture "probe-multi.json") "/v/m.mkv" 0))

(defun elff-streams-test--cmd ()
  "Return a command with one entry for each stream of the fixture."
  (make-elff-cmd
   :inputs (list (make-elff-input :file "/v/m.mkv" :kind 'main))
   :outputs (list (make-elff-output
                   :file "{base}.mkv"
                   :streams (elff-entries-for-media (elff-streams-test--multi))))))

(defun elff-streams-test--sources (cmd)
  "Return the sources of the entries of CMD."
  (mapcar (lambda (e) (plist-get e :source)) (elff-cmd-entries cmd)))

(ert-deftest elff-streams-entries-for-media ()
  (should (equal (mapcar (lambda (e) (plist-get e :source))
                         (elff-entries-for-media (elff-streams-test--multi)))
                 '("0:v:0" "0:a:0" "0:a:1" "0:s:0" "0:t:0"))))

(ert-deftest elff-streams-image-subtitle-copies ()
  "An image subtitle entry copies the stream.
No text encoder can encode an image subtitle.  So the default encoder of
the container must not take it."
  (let* ((media (elff-probe-parse (elff-test-read-fixture "probe-pgs.json")
                                  "/v/m.mkv" 0))
         (subs (cl-remove 'subtitle (elff-entries-for-media media)
                          :key #'elff-entry-type :test-not #'eq)))
    (should subs)
    (dolist (e subs)
      (should (equal (plist-get e :opts) '(("c" . "copy")))))))

(ert-deftest elff-streams-text-subtitle-has-no-copy ()
  "A text subtitle entry has no copy option."
  (let ((sub (cl-find 'subtitle
                      (elff-entries-for-media (elff-streams-test--multi))
                      :key #'elff-entry-type)))
    (should-not (plist-get sub :opts))))

(ert-deftest elff-streams-cover-copies ()
  (let* ((media (elff-probe-parse (elff-test-read-fixture "probe-cover.json") "/v/c.flac" 0))
         (cover (cl-find 'video (elff-entries-for-media media) :key #'elff-entry-type)))
    (should (equal (plist-get cover :opts) '(("c" . "copy"))))))

(ert-deftest elff-streams-entry-type-and-input ()
  (should (eq (elff-entry-type (elff-entry-new "1:a:0?")) 'audio))
  (should (eq (elff-entry-type (elff-entry-new "0:t:0")) 'attachment))
  (should (eq (elff-entry-type (elff-entry-new "0:s")) 'subtitle))
  (should (eq (elff-entry-type (elff-entry-new "[v1]")) 'video))
  (should (eq (elff-entry-type (elff-entry-new "[a2]")) 'audio))
  (should (equal (elff-entry-input (elff-entry-new "1:a:0")) 1))
  (should-not (elff-entry-input (elff-entry-new "[a2]"))))

(ert-deftest elff-streams-output-number ()
  ;; Drop entry 1 (0:a:0): entry 2 becomes a:0.
  (let ((cmd (elff-streams-test--cmd)))
    (should (equal (elff-entry-output-number cmd 2) "a:1"))
    (elff-entry-set cmd 1 :drop t)
    (should (equal (elff-entry-output-number cmd 2) "a:0"))
    (should-not (elff-entry-output-number cmd 1))))

(ert-deftest elff-streams-entry-set-opts ()
  (let ((cmd (elff-streams-test--cmd)))
    (elff-entry-set cmd 1 :opts '("c" . "libopus"))
    (elff-entry-set cmd 1 :opts '("b" . "128k"))
    (should (equal (plist-get (nth 1 (elff-cmd-entries cmd)) :opts)
                   '(("c" . "libopus") ("b" . "128k"))))
    (elff-entry-set cmd 1 :opts '("c"))
    (should (equal (plist-get (nth 1 (elff-cmd-entries cmd)) :opts)
                   '(("b" . "128k"))))
    (elff-entry-set cmd 1 :tags '("language" . "eng"))
    (should (equal (plist-get (nth 1 (elff-cmd-entries cmd)) :tags)
                   '(("language" . "eng"))))
    (should-error (elff-entry-set cmd 9 :drop t) :type 'user-error)))

(ert-deftest elff-streams-default-flag-exclusive ()
  ;; Default on 2 then on 1: only 1 has it.
  (let ((cmd (elff-streams-test--cmd)))
    (elff-entry-set-default cmd 2 t)
    (should (equal (plist-get (nth 2 (elff-cmd-entries cmd)) :disposition) '(default)))
    (elff-entry-set-forced cmd 2 t)
    (elff-entry-set-default cmd 1 t)
    (should (equal (plist-get (nth 1 (elff-cmd-entries cmd)) :disposition) '(default)))
    (should (equal (plist-get (nth 2 (elff-cmd-entries cmd)) :disposition) '(forced)))
    (elff-entry-set-default cmd 1 nil)
    (should-not (plist-get (nth 1 (elff-cmd-entries cmd)) :disposition))))

(ert-deftest elff-streams-move-and-duplicate ()
  (let ((cmd (elff-streams-test--cmd)))
    (elff-entry-set cmd 2 :opts '("c" . "libopus"))
    ;; Duplicate 2: the copy has the source only.
    (elff-entry-duplicate cmd 2)
    (should (equal (elff-streams-test--sources cmd)
                   '("0:v:0" "0:a:0" "0:a:1" "0:a:1" "0:s:0" "0:t:0")))
    (should-not (plist-get (nth 3 (elff-cmd-entries cmd)) :opts))
    (should (equal (plist-get (nth 2 (elff-cmd-entries cmd)) :opts) '(("c" . "libopus"))))
    ;; Move 3 to 1: the copy is entry 1, so its output number is a:0.
    (elff-entry-move cmd 3 1)
    (should (equal (elff-streams-test--sources cmd)
                   '("0:v:0" "0:a:1" "0:a:0" "0:a:1" "0:s:0" "0:t:0")))
    (should-not (plist-get (nth 1 (elff-cmd-entries cmd)) :opts))
    (should (equal (elff-entry-output-number cmd 1) "a:0"))))

(defun elff-streams-test--media (fixture)
  "Return the media list for the probe FIXTURE as input 0."
  (list (elff-probe-parse (elff-test-read-fixture fixture) "/v/f.mkv" 0)))

(ert-deftest elff-streams-resolve-missing-renumbers ()
  ;; The file has one audio stream.  The entry for 0:a:1 goes away, and
  ;; the entry for 0:a:0 keeps its codec.
  (let ((cmd (elff-streams-test--cmd)))
    (elff--entries-put cmd (butlast (elff-cmd-entries cmd)))
    (elff-entry-set cmd 1 :opts '("c" . "libmp3lame"))
    (elff-entry-set cmd 2 :opts '("c" . "libopus"))
    (pcase-let ((`(,resolved . ,notes)
                 (elff-streams-resolve cmd (elff-streams-test--media "probe-movie.json"))))
      (should-not (member "0:a:1" (elff-streams-test--sources resolved)))
      (should (equal notes '("0:a:1 is missing")))
      (let ((argv (elff-render resolved "ffmpeg")))
        (should (equal (cadr (member "-c:a:0" argv)) "libmp3lame"))
        (should-not (member "-c:a:1" argv))))
    ;; CMD does not change.
    (should (member "0:a:1" (elff-streams-test--sources cmd))))
  ;; Entry 1 dropped: the entry for 0:a:1 becomes output a:0.
  (let ((cmd (elff-streams-test--cmd)))
    (elff-entry-set cmd 1 :drop t)
    (elff-entry-set cmd 2 :opts '("c" . "libopus"))
    (let ((argv (elff-render
                 (car (elff-streams-resolve cmd (elff-streams-test--media "probe-multi.json")))
                 "ffmpeg")))
      (should-not (member "0:a:0" argv))
      (should (equal (cadr (member "-c:a:0" argv)) "libopus")))))

(ert-deftest elff-streams-resolve-type-wide-and-others ()
  (let ((cmd (elff-streams-test--cmd))
        (media (elff-streams-test--media "probe-multi.json")))
    (elff--entries-put cmd (list (elff-entry-new "0:v?") (elff-entry-new "0:a:0")))
    (elff-entry-set cmd 0 :opts '("c" . "copy"))
    (let ((resolved (car (elff-streams-resolve cmd media))))
      (should (equal (elff-streams-test--sources resolved)
                     '("0:v:0" "0:a:0" "0:a:1" "0:s:0" "0:t:0")))
      ;; The expanded entry has the settings of the type-wide entry.
      (should (equal (plist-get (car (elff-cmd-entries resolved)) :opts)
                     '(("c" . "copy")))))
    (setf (elff-output-drop-others (car (elff-cmd-outputs cmd))) '(audio))
    (should (equal (elff-streams-test--sources (car (elff-streams-resolve cmd media)))
                   '("0:v:0" "0:a:0" "0:s:0" "0:t:0")))))

(ert-deftest elff-streams-resolve-other-cover-copies ()
  "An other stream of cover art gets the same copy option as a new entry."
  (let* ((media (elff-streams-test--media "probe-cover.json"))
         (cmd (make-elff-cmd
               :outputs (list (make-elff-output
                               :file "{base}.mka"
                               :streams (list (elff-entry-new "0:a:0"))))))
         (entries (elff-cmd-entries (car (elff-streams-resolve cmd media)))))
    (should (equal (mapcar (lambda (e) (plist-get e :source)) entries)
                   '("0:a:0" "0:v:0")))
    (should (equal (plist-get (nth 1 entries) :opts) '(("c" . "copy"))))
    (should-not (plist-get (nth 0 entries) :opts))))

(ert-deftest elff-streams-resolve-optional ()
  (let ((cmd (elff-streams-test--cmd))
        (media (elff-streams-test--media "probe-movie.json")))
    (elff--entries-put cmd (list (elff-entry-new "0:v:0?") (elff-entry-new "0:a:1?")
                                 (elff-entry-new "0:a")))
    (setf (elff-output-drop-others (car (elff-cmd-outputs cmd))) '(subtitle))
    (pcase-let ((`(,resolved . ,notes) (elff-streams-resolve cmd media)))
      (should (equal (elff-streams-test--sources resolved) '("0:v:0" "0:a:0")))
      (should-not notes))))


(ert-deftest elff-model-old-plist-converts ()
  (let* ((cmd (elff-cmd-from-plist
               '(:task convert
                 :outputs ((:file "{base}.opus" :maps ("0:v?" "0:a:0")
                            :opts (("c:a" . "libopus")))))))
         (out (car (elff-cmd-outputs cmd))))
    (should-not (plist-member (elff-cmd-to-plist cmd) :task))
    (should (equal (elff-streams-test--sources cmd) '("0:v?" "0:a:0")))
    (should (equal (elff-output-opts out) '(("c:a" . "libopus")))))
  (should (equal (elff-streams-test--sources
                  (elff-cmd-from-plist '(:outputs ((:file "x.mkv")))))
                 '("0:v:0?" "0:a:0?" "0:s:0?")))
  ;; The plist form keeps the entries.
  (let ((cmd (elff-streams-test--cmd)))
    (elff-entry-set cmd 1 :drop t)
    (should (equal (elff-cmd-entries (elff-cmd-copy cmd))
                   (elff-cmd-entries cmd))))
  ;; An output with no entries keeps no entries.
  (should-not (elff-cmd-entries
               (elff-cmd-copy (make-elff-cmd :outputs (list (make-elff-output :file "x.mkv")))))))


(ert-deftest elff-streams-graph-entry-refuses-duplicate-and-drop ()
  (let ((cmd (make-elff-cmd
              :outputs (list (make-elff-output
                              :file "x.mkv"
                              :streams (list (elff-entry-new "0:v:0")
                                             (elff-entry-new "[a1]")))))))
    (dolist (call (list (lambda () (elff-entry-duplicate cmd 1))
                        (lambda () (elff-entry-set cmd 1 :drop t))))
      (let ((err (should-error (funcall call) :type 'user-error)))
        (should (equal (cadr err) "A graph output cannot be copied or dropped.  Remove its filter step instead"))))
    (should (= (length (elff-cmd-entries cmd)) 2))
    (should-not (plist-get (nth 1 (elff-cmd-entries cmd)) :drop))
    (elff-entry-set cmd 1 :tags (cons "title" "x"))
    (elff-entry-set cmd 0 :drop t)
    (should (eq (plist-get (nth 0 (elff-cmd-entries cmd)) :drop) t))))

(provide 'elff-streams-test)
;;; elff-streams-test.el ends here
