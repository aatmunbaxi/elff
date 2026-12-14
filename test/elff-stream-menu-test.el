;;; elff-stream-menu-test.el --- Tests for the stream table and submenus  -*- lexical-binding: t; -*-

;;; Commentary:

;; These tests check the lines of the stream table, the fields of the
;; stream submenu, and the chain menu for one stream.  They do not open
;; a transient menu.  Row N of the table is the entry with the index
;; N - 1.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'elff-test-helper)
(require 'elff)

(defmacro elff-stream-menu-test--session (var &rest body)
  "Run BODY with VAR bound to a session on the multi-stream fixture.
The caps accessors use the fixtures."
  (declare (indent 1))
  `(elff-test-with-caps
     (cl-letf (((symbol-function 'elff-probe)
                (lambda (f &rest _)
                  (elff-probe-parse
                   (elff-test-read-fixture "probe-multi.json") f)))
               (elff-filter-check nil))
       (let ((,var (elff-session-new '("/n/m.mkv"))))
         ,@body))))

(defun elff-stream-menu-test--line (session row)
  "Return line ROW of the stream table of SESSION, from 1.
The first three lines are the default rows."
  (nth (+ 2 row) (elff--stream-table-lines session)))

(defmacro elff-stream-menu-test--with-scope (scope &rest body)
  "Run BODY with SCOPE as the scope of every transient prefix."
  (declare (indent 1))
  `(cl-letf (((symbol-function 'transient-scope) (lambda (&rest _) ,scope)))
     ,@body))

(defun elff-stream-menu-test--field (name)
  "Return the suffix object of the field command NAME."
  (get name 'transient--suffix))

(defun elff-stream-menu-test--entry (session index)
  "Return the entry INDEX of the command of SESSION, from 0."
  (nth index (elff-cmd-entries (elff-session-cmd session))))

(ert-deftest elff-stream-menu-table-lines ()
  (elff-stream-menu-test--session s
    (should (equal (mapcar #'substring-no-properties
                           (elff--stream-table-lines s))
                   '(" v  all video   → (container default)"
                     " a  all audio   → (container default)"
                     " s  all subs    → (container default)"
                     " 1  v:0  0:v:0  und h264 1280x720 25 fps yuv420p  → (all video)"
                     " 2  a:0  0:a:0  eng aac stereo 44.1 kHz  → (all audio)"
                     " 3  a:1  0:a:1  jpn aac 5.1 44.1 kHz \"Japanese\"  → (all audio)"
                     " 4  s:0  0:s:0  eng subrip  → (all subs)"
                     " 5  t:0  0:t:0  und attachment  → copy")))))

(ert-deftest elff-stream-menu-table-default-rows ()
  (elff-stream-menu-test--session s
    (let ((cmd (elff-session-cmd s)))
      (elff-set-target-codec cmd 'video "libx264")
      (elff-set-target-opt cmd 'video "crf" "23")
      (elff-set-target-codec cmd 'audio "libopus")
      (elff-set-target-opt cmd 'audio "b" "128k")
      (elff-set-target-chain cmd 'audio '(("loudnorm")))
      (elff-set-target-codec cmd 'subtitle "copy"))
    (should (equal (mapcar #'substring-no-properties
                           (seq-take (elff--stream-table-lines s) 3))
                   '(" v  all video   → libx264 crf 23"
                     " a  all audio   → libopus 128k, filters: loudnorm"
                     " s  all subs    → copy")))))

(ert-deftest elff-stream-menu-table-entry-settings ()
  (elff-stream-menu-test--session s
    (elff-set-target-codec (elff-session-cmd s) 2 "libopus")
    (elff-set-target-opt (elff-session-cmd s) 2 "b" "128k")
    (should (string-suffix-p "→ libopus 128k"
                             (elff-stream-menu-test--line s 3)))))

(ert-deftest elff-stream-menu-table-dropped ()
  (elff-stream-menu-test--session s
    (elff-entry-set (elff-session-cmd s) 1 :drop t)
    (let ((line (elff-stream-menu-test--line s 2)))
      (should (equal (substring-no-properties line)
                     " 2  --   0:a:0  eng aac stereo 44.1 kHz  → dropped"))
      (should (eq (get-text-property (1- (length line)) 'face line)
                  'shadow)))
    ;; The subtitles are copied.  The mp4 format cannot hold subrip.
    (elff-set-target-codec (elff-session-cmd s) 'subtitle "copy")
    (elff-set-container (elff-session-cmd s) "mp4" (elff-session-media s))
    (should (string-match-p
             "→ dropped: The mp4 format cannot hold "
             (elff-stream-menu-test--line s 4)))))

(ert-deftest elff-stream-menu-table-graph-entry ()
  (elff-stream-menu-test--session s
    (let ((cmd (elff-session-cmd s)))
      (elff-set-target-codec cmd 'video "libx264")
      (elff-set-target-opt cmd 'video "crf" "23")
      (elff-graph-add cmd (elff-session-media s) "hflip" nil '("0:v:0")))
    (should (equal (substring-no-properties (elff-stream-menu-test--line s 2))
                   " 2  v:0  [v1]   from hflip  → libx264 crf 23 (all video)"))
    (should (string-suffix-p "→ dropped: Used by the filter graph."
                             (elff-stream-menu-test--line s 1)))))

(ert-deftest elff-stream-menu-codec-field-entry ()
  (elff-stream-menu-test--session s
    (let ((obj (elff-stream-menu-test--field 'elff--s-codec)))
      (cl-letf (((symbol-function 'elff-read-encoder)
                 (lambda (&rest _) "libopus")))
        (elff-stream-menu-test--with-scope (cons s 2)
          (transient-infix-set obj (elff--field-read obj))
          (should (equal (transient-format-value obj) "libopus"))))
      (should (equal (plist-get (elff-stream-menu-test--entry s 2) :opts)
                     '(("c" . "libopus"))))
      (should (null (elff-output-opts (elff--output s))))
      ;; Another entry shows the default of its type.
      (elff-set-target-codec (elff-session-cmd s) 'audio "aac")
      (elff-stream-menu-test--with-scope (cons s 1)
        (should (equal (substring-no-properties (transient-format-value obj))
                       "(default: aac)"))))))

(ert-deftest elff-stream-menu-codec-field-type ()
  (elff-stream-menu-test--session s
    (let ((obj (elff-stream-menu-test--field 'elff--s-codec)))
      (cl-letf (((symbol-function 'elff-read-encoder)
                 (lambda (&rest _) "libopus")))
        (elff-stream-menu-test--with-scope (cons s 'audio)
          (transient-infix-set obj (elff--field-read obj))))
      (should (equal (elff-output-opts (elff--output s))
                     '(("c:a" . "libopus"))))
      (should (null (plist-get (elff-stream-menu-test--entry s 2) :opts))))))

(ert-deftest elff-stream-menu-copied-entry-refuses ()
  (elff-stream-menu-test--session s
    (elff-set-target-codec (elff-session-cmd s) 2 "copy")
    (dolist (name '(elff--s-bitrate elff--s-encoder-option elff--s-channels))
      (let ((obj (elff-stream-menu-test--field name))
            (shown nil))
        (cl-letf (((symbol-function 'message)
                   (lambda (fmt &rest args) (setq shown (apply #'format fmt args)))))
          (elff-stream-menu-test--with-scope (cons s 2)
            (should (equal (substring-no-properties (transient-format-value obj))
                           "(copy)"))
            (should (eq (elff--field-read obj) 'elff--unchanged))))
        (should (equal shown "This stream is copied.  Select an encoder first"))))
    ;; The codec field stays open.  It selects the encoder.
    (let ((obj (elff-stream-menu-test--field 'elff--s-codec)))
      (cl-letf (((symbol-function 'elff-read-encoder)
                 (lambda (&rest _) "libopus")))
        (elff-stream-menu-test--with-scope (cons s 2)
          (transient-infix-set obj (elff--field-read obj))))
      (should (equal (plist-get (elff-stream-menu-test--entry s 2) :opts)
                     '(("c" . "libopus")))))))

(ert-deftest elff-stream-menu-codec-refits ()
  "A codec change sets the automatic drops again."
  (elff-stream-menu-test--session s
    (let ((cmd (elff-session-cmd s)))
      (elff-set-target-codec cmd 0 "copy")
      (elff-set-container cmd "webm" (elff-session-media s))
      (should (stringp (plist-get (elff-stream-menu-test--entry s 0) :drop)))
      (cl-letf (((symbol-function 'elff-read-encoder)
                 (lambda (&rest _) "libvpx-vp9")))
        (elff-stream-menu-test--with-scope (cons s 0)
          (let ((obj (elff-stream-menu-test--field 'elff--s-codec)))
            (transient-infix-set obj (elff--field-read obj)))))
      (should (null (plist-get (elff-stream-menu-test--entry s 0) :drop))))))

(ert-deftest elff-stream-menu-entry-fields ()
  (elff-stream-menu-test--session s
    (let ((answers (list "fra" "French")))
      (cl-letf (((symbol-function 'read-string)
                 (lambda (&rest _) (pop answers))))
        (elff-stream-menu-test--with-scope (cons s 2)
          (dolist (name '(elff--s-language elff--s-title elff--s-default
                                           elff--s-keep))
            (let ((obj (elff-stream-menu-test--field name)))
              (transient-infix-set obj (elff--field-read obj)))))))
    (let ((e (elff-stream-menu-test--entry s 2)))
      (should (equal (plist-get e :tags)
                     '(("language" . "fra") ("title" . "French"))))
      (should (equal (plist-get e :disposition) '(default)))
      (should (eq (plist-get e :drop) t)))
    (elff-stream-menu-test--with-scope (cons s 1)
      (should (equal (substring-no-properties
                      (transient-format-value
                       (elff-stream-menu-test--field 'elff--s-language)))
                     "(default: eng)")))))

(ert-deftest elff-stream-menu-move-follows-entry ()
  (elff-stream-menu-test--session s
    (let ((scope (cons s 2)))
      (cl-letf (((symbol-function 'read-number) (lambda (&rest _) 2)))
        (elff-stream-menu-test--with-scope scope
          (elff--stream-do-move)))
      (should (equal (cdr scope) 1))
      (should (equal (plist-get (elff-stream-menu-test--entry s 1) :source)
                     "0:a:1")))))

(ert-deftest elff-stream-menu-keep-others ()
  (elff-stream-menu-test--session s
    (let ((obj (elff-stream-menu-test--field 'elff--s-keep-others)))
      (elff-stream-menu-test--with-scope (cons s 'audio)
        (should (equal (transient-format-value obj) "yes"))
        (transient-infix-set obj (elff--field-read obj))
        (should (equal (transient-format-value obj) "no")))
      (should (memq 'audio (elff-output-drop-others (elff--output s)))))))

(ert-deftest elff-stream-menu-visible-fields ()
  (elff-stream-menu-test--session s
    (let ((media (elff-session-media s)))
      (elff-graph-add (elff-session-cmd s) media "hflip" nil '("0:v:0"))
      ;; Row 2 is the graph entry [v1].  It has no filters and no size.
      (elff-stream-menu-test--with-scope (cons s 1)
        (should-not (elff--stream-size-p))
        (should-not (elff--stream-filters-p)))
      ;; The attachment has keep, language, and title only.
      (elff-stream-menu-test--with-scope (cons s 5)
        (should-not (elff--stream-encoding-p))
        (should (elff--stream-entry-p)))
      (elff-stream-menu-test--with-scope (cons s 'video)
        (should (elff--stream-filters-p))
        (should-not (elff--stream-entry-p))))))

(ert-deftest elff-stream-menu-header ()
  (elff-stream-menu-test--session s
    (should (equal (elff--stream-menu-header (cons s 'video))
                   "All video streams"))
    (should (equal (elff--stream-menu-header (cons s 2))
                   " 3  a:1  0:a:1  jpn aac 5.1 44.1 kHz \"Japanese\"  → (all audio)"))))

(ert-deftest elff-stream-menu-chain-target ()
  (elff-stream-menu-test--session s
    (cl-letf (((symbol-function 'elff-read-filter) (lambda (&rest _) "volume"))
              ((symbol-function 'elff-read-filter-args) (lambda (&rest _) nil)))
      (elff-stream-menu-test--with-scope (cons s 2)
        (elff--chain-do-add)
        (should (equal (elff--chain-title) "Audio filters: stream 3 (a:1 jpn)"))))
    (should (equal (plist-get (elff-stream-menu-test--entry s 2) :filters)
                   '(("volume"))))
    (should (null (elff-output-afilters (elff--output s))))
    (elff-stream-menu-test--with-scope (cons s 'audio)
      (should (equal (elff--chain-title) "Audio filters: all audio")))))

(ert-deftest elff-stream-menu-chain-graph-entry-refuses ()
  (elff-stream-menu-test--session s
    (elff-graph-add (elff-session-cmd s) (elff-session-media s)
                    "hflip" nil '("0:v:0"))
    (let ((err (should-error (elff--chain-add s 1 nil "hflip" nil)
                             :type 'user-error)))
      (should (equal (cadr err) "This stream comes from the filter graph.  Change its filters in the graph menu")))))

(defun elff-stream-menu-test--keys (children)
  "Return the keys of the suffix specs CHILDREN.  Skip a spec with no key."
  (delq nil (mapcar (lambda (spec) (plist-get (cdr spec) :key)) children)))

(ert-deftest elff-stream-menu-table-children ()
  (elff-stream-menu-test--session s
    (elff-stream-menu-test--with-scope s
      (should (equal (elff-stream-menu-test--keys
                      (elff--stream-table-children nil))
                     '("v" "a" "s" "1" "2" "3" "4" "5")))
      (dotimes (_ 5)
        (elff-entry-duplicate (elff-session-cmd s) 0))
      (let ((children (elff--stream-table-children nil)))
        (should (equal (elff-stream-menu-test--keys children)
                       '("v" "a" "s" "1" "2" "3" "4" "5" "6" "7" "8" "9" "#")))
        ;; Row 10 shows as text.
        (should (= (length children) 14))))))

(ert-deftest elff-stream-menu-row-target ()
  (elff-stream-menu-test--session s
    (should (eq (elff--row-target s "v") 'video))
    (should (eq (elff--row-target s "s") 'subtitle))
    (should (eql (elff--row-target s "3") 2))))

(ert-deftest elff-stream-menu-graph-entry-no-keep-no-duplicate ()
  "A graph output has no keep field and no duplicate command."
  (elff-stream-menu-test--session s
    (elff-graph-add (elff-session-cmd s) (elff-session-media s)
                    "hflip" nil '("0:v:0"))
    (elff-stream-menu-test--with-scope (cons s 1)
      (should-not (elff--stream-plain-entry-p)))
    (elff-stream-menu-test--with-scope (cons s 2)
      (should (elff--stream-plain-entry-p)))
    (elff-stream-menu-test--with-scope (cons s 'video)
      (should-not (elff--stream-plain-entry-p)))))

(ert-deftest elff-stream-menu-output-name-fits-container ()
  "A new extension in the Output name field fits the entries."
  (elff-stream-menu-test--session s
    (let ((obj (elff-stream-menu-test--field 'elff--f-output-pattern)))
      (elff-stream-menu-test--with-scope s
        (transient-infix-set obj "{base}.mp4"))
      (should (equal (plist-get (elff-stream-menu-test--entry s 4) :drop)
                     "The mp4 format cannot hold attachments."))
      (elff-stream-menu-test--with-scope s
        (transient-infix-set obj "{base}.mkv"))
      (should-not (plist-get (elff-stream-menu-test--entry s 4) :drop)))))

(provide 'elff-stream-menu-test)
;;; elff-stream-menu-test.el ends here
