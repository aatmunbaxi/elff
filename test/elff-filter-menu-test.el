;;; elff-filter-menu-test.el --- Tests for the filter chain menus  -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'elff-test-helper)
(require 'elff)

(defmacro elff-filter-menu-test--session (var &rest body)
  "Run BODY with VAR bound to a session on a stubbed probe."
  (declare (indent 1))
  `(cl-letf (((symbol-function 'elff-probe)
              (lambda (f) (elff-probe-parse
                           (elff-test-read-fixture "probe-movie.json") f)))
             (elff-filter-check nil))
     (let ((,var (elff-session-new '("/n/a.mkv"))))
       ,@body)))

(defun elff-filter-menu-test--lines (session)
  "Return the video chain lines of SESSION."
  (elff--chain-lines session 'video))

(ert-deftest elff-filter-menu-chain-lines ()
  (elff-filter-menu-test--session s
    (elff--chain-add s 'video nil "crop" '(("w" . "100") ("h" . "100")))
    (elff--chain-add s 'video nil "hflip" nil)
    (should (equal (elff-filter-menu-test--lines s)
                   '("1. crop=w=100:h=100" "2. hflip")))))

(ert-deftest elff-filter-menu-chain-lines-check ()
  (elff-filter-menu-test--session s
    (elff--chain-add s 'video nil "hflip" nil)
    (cl-letf (((symbol-function 'elff-check) (lambda (_) nil))
              (elff-filter-check t))
      (should (equal (elff-filter-menu-test--lines s)
                     '("1. hflip" "Filter check: OK."))))
    (cl-letf (((symbol-function 'elff-check) (lambda (_) nil))
              (elff-filter-check t))
      (elff--chain-delete s 'video 1)
      (should (null (elff-filter-menu-test--lines s))))))

(ert-deftest elff-filter-menu-chain-insert-edit ()
  (elff-filter-menu-test--session s
    (elff--chain-add s 'video nil "hflip" nil)
    (elff--chain-add s 'video 1 "crop" '(("w" . "1")))
    (elff--chain-edit s 'video 1 '(("w" . "2")))
    (should (equal (elff-filter-menu-test--lines s)
                   '("1. crop=w=2" "2. hflip")))
    (should-error (elff--chain-edit s 'video 3 nil) :type 'user-error)))

(ert-deftest elff-filter-menu-chain-move ()
  (elff-filter-menu-test--session s
    (elff--chain-add s 'video nil "crop" '(("w" . "100") ("h" . "100")))
    (elff--chain-add s 'video nil "hflip" nil)
    (elff--chain-move s 'video 2 1)
    (should (equal (mapcar #'car (elff--chain s 'video))
                   '("hflip" "crop")))))

(ert-deftest elff-filter-menu-chain-delete-empty ()
  (elff-filter-menu-test--session s
    (should-error (elff--chain-delete s 'video 1) :type 'user-error)))

(ert-deftest elff-filter-menu-chain-add-graph ()
  (elff-filter-menu-test--session s
    (setf (elff-cmd-graph (elff-session-cmd s))
          (list (make-elff-chain :filters '(("hflip")))))
    (elff--chain-add s 'video nil "hflip" nil)
    (should (equal (elff-filter-menu-test--lines s) '("1. hflip")))))

(ert-deftest elff-filter-menu-audio-chain ()
  (elff-filter-menu-test--session s
    (elff--chain-add s 'audio nil "aecho" nil)
    (should (equal (elff--chain-lines s 'audio) '("1. aecho")))
    (should (null (elff--chain-lines s 'video)))))

(ert-deftest elff-filter-menu-header-check ()
  (elff-filter-menu-test--session s
    (should-not (string-match-p "Filter check" (elff--header s)))
    (elff--chain-add s 'video nil "hflip" nil)
    (cl-letf (((symbol-function 'elff-check) (lambda (_) "ffmpeg: bad"))
              (elff-filter-check t))
      (should (string-match-p "Filter check failed\\. ffmpeg: bad"
                              (elff--header s))))
    (should-not (string-match-p "Filter check" (elff--header s)))))

;;;; Graph menu

(defmacro elff-filter-menu-test--graph (var &rest body)
  "Run BODY with VAR bound to a session, with the caps from the fixtures.
The command of the session keeps all streams of the movie."
  (declare (indent 1))
  `(elff-test-with-caps
     (elff-filter-menu-test--session ,var
       ,@body)))

(defmacro elff-filter-menu-test--answers (answers numbers &rest body)
  "Run BODY with queued answers for the minibuffer.
ANSWERS is the list of answers for `completing-read'.  NUMBERS is the
list of answers for `read-number'.  BODY can read the variable
`prompts', the list of the prompts of `completing-read'."
  (declare (indent 2))
  `(let ((answers ,answers)
         (numbers ,numbers)
         (prompts nil))
     (cl-letf (((symbol-function 'completing-read)
                (lambda (prompt &rest _)
                  (setq prompts (append prompts (list prompt)))
                  (if answers (pop answers) (error "No answer for %s" prompt))))
               ((symbol-function 'read-number)
                (lambda (prompt &rest _)
                  (if numbers (pop numbers) (error "No number for %s" prompt)))))
       ,@body
       (should (null answers))
       (should (null numbers)))))

(defun elff-filter-menu-test--block (lines heading)
  "Return the lines of LINES after HEADING up to the next heading."
  (cl-loop for line in (cdr (member heading lines))
           while (string-prefix-p "  " line)
           collect line))

(defun elff-filter-menu-test--hflip (session)
  "Add the step hflip on 0:v:0 to the graph of SESSION."
  (elff-graph-add (elff-session-cmd session)
                  (elff-session-media session)
                  "hflip" nil '("0:v:0")))

(ert-deftest elff-filter-menu-graph-pad-lines-empty ()
  (elff-filter-menu-test--graph s
    (let ((lines (elff--graph-pad-lines s)))
      (should (equal (car lines) "Inputs (use many times):"))
      (should (equal (elff-filter-menu-test--block
                      lines "Inputs (use many times):")
                     '("  0:v:0  video  h264 1280x720"
                       "  0:a:0  audio  aac stereo eng")))
      (should (equal (elff-filter-menu-test--block
                      lines "Not used yet (go to the output):")
                     '("  (none)")))
      (should (equal (car (last lines)) "Also kept from the input: 0:v:0 0:a:0 0:s:0 0:s:1")))))

(ert-deftest elff-filter-menu-graph-pad-lines-hflip ()
  (elff-filter-menu-test--graph s
    (elff-filter-menu-test--hflip s)
    (let ((lines (elff--graph-pad-lines s)))
      (should (equal (elff-filter-menu-test--block
                      lines "Not used yet (go to the output):")
                     '("  [v1]  video  from hflip")))
      (should (equal (car (last lines)) "Also kept from the input: 0:a:0 0:s:0 0:s:1")))))

(ert-deftest elff-filter-menu-graph-step-lines ()
  (elff-filter-menu-test--graph s
    (should (equal (elff--graph-step-lines s) '("No filters.")))
    (elff-filter-menu-test--hflip s)
    (should (equal (elff--graph-step-lines s)
                   '("1. [0:v:0] hflip [v1]")))
    (cl-letf (((symbol-function 'elff-check) (lambda (_) nil))
              (elff-filter-check t))
      (should (equal (elff--graph-step-lines s)
                     '("1. [0:v:0] hflip [v1]" "Filter check: OK."))))
    (elff-entry-set (elff-session-cmd s) 0 :drop nil)
    (should (equal (elff--graph-step-lines s)
                   '("1. [0:v:0] hflip [v1]"
                     "Warning: The output gets 2 video streams.")))))

(ert-deftest elff-filter-menu-graph-add-interactive ()
  (elff-filter-menu-test--graph s
    (elff-filter-menu-test--hflip s)
    (elff-filter-menu-test--answers '("overlay" "0:v:0" "v1" "") nil
      (elff--graph-add-interactive s))
    (let ((step (nth 1 (elff-cmd-graph (elff-session-cmd s)))))
      (should (equal (elff-chain-in step) '("0:v:0" "v1"))))
    (should (equal (elff-filter-menu-test--block
                    (elff--graph-pad-lines s)
                    "Not used yet (go to the output):")
                   '("  [v2]  video  from overlay")))))

(ert-deftest elff-filter-menu-graph-add-single-pad ()
  (elff-filter-menu-test--graph s
    (elff-filter-menu-test--answers '("hflip" "") nil
      (elff--graph-add-interactive s)
      (should (equal prompts '("Filter: " "Option of hflip: "))))
    (should (equal (elff-chain-in
                    (car (elff-cmd-graph (elff-session-cmd s))))
                   '("0:v:0")))))

(ert-deftest elff-filter-menu-graph-add-dynamic ()
  (elff-filter-menu-test--graph s
    (elff-graph-add (elff-session-cmd s)
                    (elff-session-media s)
                    "asplit" nil '("0:a:0") 2)
    (elff-filter-menu-test--answers '("amix" "a1" "a2" "") '(2)
      (elff--graph-add-interactive s)
      (should (= 2 (cl-count-if (lambda (p) (string-prefix-p "Input" p)) prompts))))
    (let ((step (nth 1 (elff-cmd-graph (elff-session-cmd s)))))
      (should (equal (elff-chain-in step) '("a1" "a2")))
      (should (equal (cdr (car (elff-chain-filters step)))
                     '(("inputs" . "2")))))))

(ert-deftest elff-filter-menu-graph-add-dynamic-outputs ()
  (elff-filter-menu-test--graph s
    (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "")))
      (elff-filter-menu-test--answers '("split") '(3)
        (elff--graph-add-interactive s)))
    (should (equal (elff-chain-out
                    (car (elff-cmd-graph (elff-session-cmd s))))
                   '("v1" "v2" "v3")))))

(ert-deftest elff-filter-menu-graph-count-minimum ()
  (elff-filter-menu-test--graph s
    (elff-filter-menu-test--answers nil '(0 -1 3)
      (should (= 3 (elff--graph-read-count "amix" 'in))))))

(ert-deftest elff-filter-menu-graph-edit-delete ()
  (elff-filter-menu-test--graph s
    (elff-filter-menu-test--hflip s)
    (elff--graph-edit s 1 '(("enable" . "1")))
    (should (equal (elff--graph-step-lines s)
                   '("1. [0:v:0] hflip=enable=1 [v1]")))
    (elff--graph-delete s 1)
    (should (null (elff-cmd-graph (elff-session-cmd s))))
    (should (equal (elff-test-kept-sources (elff-session-cmd s))
                   '("0:v:0" "0:a:0" "0:s:0" "0:s:1")))
    (should-error (elff--graph-delete s 1) :type 'user-error)))

(ert-deftest elff-filter-menu-graph-clear ()
  (elff-filter-menu-test--graph s
    (elff-filter-menu-test--hflip s)
    (elff--graph-clear s)
    (should (null (elff-cmd-graph (elff-session-cmd s))))
    (should (equal (elff-test-kept-sources (elff-session-cmd s))
                   '("0:v:0" "0:a:0" "0:s:0" "0:s:1")))))

(ert-deftest elff-filter-menu-graph-open-with-chains ()
  (elff-filter-menu-test--graph s
    (elff--chain-add s 'video nil "hflip" nil)
    (let ((before (elff-cmd-to-plist (elff-session-cmd s)))
          (setup nil))
      (cl-letf (((symbol-function 'y-or-n-p) (lambda (_) (error "No prompt")))
                ((symbol-function 'transient-setup) (lambda (&rest _) (setq setup t))))
        (elff-graph-menu s))
      (should setup)
      (should (equal (elff-cmd-to-plist (elff-session-cmd s)) before))
      (elff-filter-menu-test--hflip s)
      (should (equal (mapcar #'car (elff--chain s 'video)) '("hflip")))
      (should (equal (elff--graph-step-lines s)
                     '("1. [0:v:0] hflip [v1]"))))))

(ert-deftest elff-filter-menu-layout ()
  (dolist (spec '(("G" . elff-graph-menu)))
    (let ((suffix (cdr (transient-get-suffix 'elff (car spec)))))
      (should (eq (plist-get suffix :command) (cdr spec)))
      (should (eq (plist-get suffix :transient) 'transient--do-recurse)))))

(ert-deftest elff-filter-menu-needs-task-menu ()
  (let (opened)
    (cl-letf (((symbol-function 'transient-setup) (lambda (&rest _) (setq opened t)))
              ((symbol-function 'transient-scope) (lambda (&rest _) nil)))
      (dolist (cmd '(elff-video-filters
                     elff-audio-filters
                     elff-graph-menu))
        (should (equal (cadr (should-error (call-interactively cmd) :type 'user-error))
                       "Open this menu from the main menu")))
      (should-not opened))))

(provide 'elff-filter-menu-test)
;;; elff-filter-menu-test.el ends here
