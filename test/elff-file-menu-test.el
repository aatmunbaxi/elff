;;; elff-file-menu-test.el --- Tests for the inputs and metadata menus  -*- lexical-binding: t; -*-

;;; Commentary:

;; These tests check the lines and the fields of the inputs menu and of
;; the metadata menu.  They do not open a transient menu.  The file name
;; decides which fixture the stub of ffprobe gives.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'elff-test-helper)
(require 'elff)

(defun elff-file-menu-test--probe (file &optional input)
  "Return the media of FILE from a fixture, as the stub of `elff-probe'.
INPUT is the input number."
  (elff-probe-parse
   (elff-test-read-fixture
    (cond ((string-match-p "commentary" file) "probe-cover.json")
          ((string-match-p "subs" file) "probe-movie.json")
          ((string-match-p "meta" file) "probe-ffmetadata.json")
          (t "probe-multi.json")))
   file input))

(defmacro elff-file-menu-test--with-session (var &rest body)
  "Run BODY with VAR bound to a session on the file /d/ep1.mkv.
The stubs make ffprobe read fixtures, and make every scope VAR."
  (declare (indent 1))
  `(elff-test-with-caps
     (cl-letf (((symbol-function 'elff-probe) #'elff-file-menu-test--probe)
               (elff-filter-check nil))
       (let ((,var (elff-session-new '("/d/ep1.mkv"))))
         (cl-letf (((symbol-function 'transient-scope) (lambda (&rest _) ,var)))
           ,@body)))))

(defun elff-file-menu-test--add (session name &optional pattern-p)
  "Add the file NAME to SESSION through the add command.
If PATTERN-P is non-nil, the user accepts the offer of a pattern."
  (cl-letf (((symbol-function 'read-file-name) (lambda (&rest _) name))
            ((symbol-function 'y-or-n-p) (lambda (&rest _) pattern-p)))
    (elff--inputs-add session)))

(defun elff-file-menu-test--set (field &rest answers)
  "Read a value for the field command FIELD and set it.
Each of ANSWERS is the result of the next prompt."
  (let ((obj (get field 'transient--suffix)))
    (cl-letf (((symbol-function 'read-string) (lambda (&rest _) (pop answers)))
              ((symbol-function 'read-number) (lambda (&rest _) (pop answers))))
      (transient-infix-set obj (elff--field-read obj)))))

(ert-deftest elff-file-menu-inputs-add-pattern ()
  (elff-file-menu-test--with-session s
    (elff-file-menu-test--add s "/d/ep1.commentary.mka" t)
    (should (equal (elff-input-file (nth 1 (elff-cmd-inputs (elff-session-cmd s))))
                   "/d/{base}.commentary.mka"))))

(ert-deftest elff-file-menu-inputs-pattern-first-occurrence ()
  (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) t)))
    (should (equal (elff--input-pattern "/d/a.mkv" "/d/a.commentary.mka")
                   "/d/{base}.commentary.mka"))
    (should (equal (elff--input-pattern "/d/ep1.mkv" "/d/ep1.commentary.mka")
                   "/d/{base}.commentary.mka"))))

(ert-deftest elff-file-menu-inputs-add-literal ()
  (elff-file-menu-test--with-session s
    (elff-file-menu-test--add s "/d/ep1.commentary.mka" nil)
    (should (equal (elff-input-file (nth 1 (elff-cmd-inputs (elff-session-cmd s))))
                   "/d/ep1.commentary.mka"))
    (elff-file-menu-test--add s "/d/other.commentary.mka" t)
    (should (equal (elff-input-file (nth 2 (elff-cmd-inputs (elff-session-cmd s))))
                   "/d/other.commentary.mka"))))

(ert-deftest elff-file-menu-inputs-keep-media-in-sync ()
  (elff-file-menu-test--with-session s
    (elff-file-menu-test--add s "/d/ep1.commentary.mka" t)
    (should (= (length (elff-session-media s)) 2))
    (should (equal (elff-stream-spec
                    (car (elff-media-streams (nth 1 (elff-session-media s)))))
                   "1:a:0"))
    (should (string-match-p "1:a:0" (mapconcat #'identity (elff--stream-table-lines s) "\n")))
    (elff--inputs-remove s 1)
    (should (= (length (elff-session-media s)) 1))
    (should (= (length (elff-cmd-inputs (elff-session-cmd s))) 1))))

(ert-deftest elff-file-menu-inputs-single-run-uses-outside-input ()
  (elff-file-menu-test--with-session s
    (let (argv)
      (elff-file-menu-test--add s "/d/ep1.commentary.mka" t)
      (cl-letf (((symbol-function 'elff--program) (lambda (&rest _) "ffmpeg"))
                ((symbol-function 'elff-run)
                 (lambda (a &rest _) (setq argv a)))
                ((symbol-function 'elff-history-add) #'ignore))
        (elff--run-session s))
      (should (member "/d/ep1.commentary.mka" argv))
      (should (member "1:a:0" argv)))))

(ert-deftest elff-file-menu-inputs-lines ()
  (elff-file-menu-test--with-session s
    (should (equal (elff--inputs-lines s) '("No outside input files.")))
    (elff-file-menu-test--add s "/d/ep1.commentary.mka" t)
    (should (equal (elff--inputs-lines s)
                   '("1  ep1.commentary.mka  (from /d/{base}.commentary.mka)  audio flac, cover art")))))

(ert-deftest elff-file-menu-inputs-delay ()
  (elff-file-menu-test--with-session s
    (elff-file-menu-test--add s "/d/ep1.commentary.mka" t)
    (elff-file-menu-test--set 'elff--i-delay "1.5")
    (should (equal (elff-opt-get (elff-input-opts (nth 1 (elff-cmd-inputs (elff-session-cmd s))))
                                 "itsoffset")
                   "1.5"))
    (elff-file-menu-test--set 'elff--i-delay "abc")
    (should (equal (elff-opt-get (elff-input-opts (nth 1 (elff-cmd-inputs (elff-session-cmd s))))
                                 "itsoffset")
                   "1.5"))
    (elff-file-menu-test--set 'elff--i-delay "")
    (should-not (elff-opt-get (elff-input-opts (nth 1 (elff-cmd-inputs (elff-session-cmd s))))
                              "itsoffset"))))

(ert-deftest elff-file-menu-inputs-charenc-needs-subtitles ()
  (elff-file-menu-test--with-session s
    (elff-file-menu-test--add s "/d/ep1.commentary.mka" t)
    (elff-file-menu-test--add s "/d/subs.mkv" nil)
    (let ((obj (get 'elff--i-charenc 'transient--suffix)))
      (cl-letf (((symbol-function 'read-number) (lambda (&rest _) 1)))
        (should (eq (elff--field-read obj) 'elff--unchanged)))
      (elff-file-menu-test--set 'elff--i-charenc 2 "cp1252")
      (should (equal (elff-opt-get (elff-input-opts (nth 2 (elff-cmd-inputs (elff-session-cmd s))))
                                   "sub_charenc")
                     "cp1252")))))

(ert-deftest elff-file-menu-metadata-title ()
  (elff-file-menu-test--with-session s
    (elff-file-menu-test--set 'elff--m-title "{base}")
    (should (equal (assoc "title" (elff-output-tags (elff--output s)))
                   '("title" . "{base}")))
    (elff-file-menu-test--set 'elff--m-title "")
    (should-not (assoc "title" (elff-output-tags (elff--output s))))))

(ert-deftest elff-file-menu-metadata-tag-reader ()
  (should (equal (elff--parse-tag "artist=A=B") '("artist" . "A=B")))
  (should (equal (elff--parse-tag "artist=") '("artist")))
  (should-error (elff--parse-tag "artist") :type 'user-error)
  (should-error (elff--parse-tag "=x") :type 'user-error)
  (elff-file-menu-test--with-session s
    (elff-file-menu-test--set 'elff--m-tag "artist=A")
    (should (equal (assoc "artist" (elff-output-tags (elff--output s)))
                   '("artist" . "A")))
    (elff-file-menu-test--set 'elff--m-tag "artist=")
    (should-not (assoc "artist" (elff-output-tags (elff--output s))))
    (should-error (elff--set-tag s "a=b" "c") :type 'user-error)))

(ert-deftest elff-file-menu-metadata-strip-and-chapters ()
  (elff-file-menu-test--with-session s
    (let ((strip (get 'elff--m-strip 'transient--suffix)))
      (elff-file-menu-test--set 'elff--m-strip)
      (should (elff-output-strip (elff--output s)))
      (should (equal (funcall (oref strip getter) s) "yes"))
      (elff-file-menu-test--set 'elff--m-strip)
      (should-not (elff-output-strip (elff--output s))))
    (should (equal (funcall (oref (get 'elff--m-chapters 'transient--suffix) getter) s)
                   "keep"))
    (elff-file-menu-test--set 'elff--m-chapters)
    (should (eq (elff-output-chapters (elff--output s)) 'drop))
    (elff-file-menu-test--set 'elff--m-chapters)
    (should (eq (elff-output-chapters (elff--output s)) 'keep))))

(ert-deftest elff-file-menu-metadata-strip-refuses-with-metadata-file ()
  (elff-file-menu-test--with-session s
    (elff-file-menu-test--add s "/d/meta.txt" nil)
    (let ((strip (get 'elff--m-strip 'transient--suffix)))
      (should (equal (funcall (oref strip getter) s)
                     "(the metadata file replaces it)"))
      (should (eq (elff--field-read strip) 'elff--unchanged))
      (should-not (elff-output-strip (elff--output s))))))

(ert-deftest elff-file-menu-inputs-remove-renumbers-media ()
  "Removing an input gives the later media their new input numbers."
  (elff-file-menu-test--with-session s
    (elff-file-menu-test--add s "/d/ep1.commentary.mka" t)
    (elff-file-menu-test--add s "/d/other.commentary.mka" nil)
    (elff--inputs-remove s 1)
    (let ((media (nth 1 (elff-session-media s))))
      (should (equal (elff-media-file media) "/d/other.commentary.mka"))
      (should (equal (mapcar #'elff-stream-input (elff-media-streams media))
                     (make-list (length (elff-media-streams media)) 1)))
      (should (equal (elff-stream-spec (car (elff-media-streams media)))
                     "1:a:0")))
    (should (member "1:a:0"
                    (mapcar (lambda (p) (plist-get p :label))
                            (elff-graph-pads (elff-session-cmd s)
                                             (elff-session-media s)))))))

(provide 'elff-file-menu-test)
;;; elff-file-menu-test.el ends here
