;;; ffmpeg-transient.el --- Build ffmpeg commands from transient menus  -*- lexical-binding: t; -*-

;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1") (transient "0.8.0"))
;; Keywords: multimedia, tools

;; This file is not part of GNU Emacs.

;;; Commentary:

;; This package builds ffmpeg commands from transient menus.  You do
;; not need to know the ffmpeg options.  The menu shows the command
;; that it builds, so you can learn the options.
;;
;; Usage:
;;
;; - Type M-x ffmpeg-transient to open the main menu.
;; - Or type M-x ffmpeg-transient-convert, ffmpeg-transient-scale,
;;   ffmpeg-transient-trim, ffmpeg-transient-extract-audio, or
;;   ffmpeg-transient-extract-subtitles to open the menu for one task.
;;
;; In Dired, the menu works on the marked files.  If no file has a mark,
;; it works on the file at point.  With more than one file, the commands
;; run one at a time.  The buffer "*ffmpeg queue*" shows their status.
;;
;; In the menu, type RET to run the command.  Type e to edit the command
;; before it runs.  An edited command runs exactly as you typed it.
;;
;; Type S in the menu to save a preset.  The presets file is the value
;; of `ffmpeg-transient-presets-file'.  You can also write presets in
;; the user option `ffmpeg-transient-presets'.  The command
;; `ffmpeg-transient-copy-preset-for-config' copies a preset in the form
;; for that option.
;;
;; To keep the command history between sessions, add
;; `ffmpeg-transient-history' to `savehist-additional-variables'.

;;; Code:

(require 'transient)
(require 'ffmpeg-transient-custom)
(require 'ffmpeg-transient-model)
(require 'ffmpeg-transient-render)
(require 'ffmpeg-transient-caps)
(require 'ffmpeg-transient-probe)
(require 'ffmpeg-transient-data)
(require 'ffmpeg-transient-text)
(require 'ffmpeg-transient-complete)
(require 'ffmpeg-transient-tasks)
(require 'ffmpeg-transient-apply)
(require 'ffmpeg-transient-run)
(require 'ffmpeg-transient-store)
(require 'ffmpeg-transient-menu)

;;;###autoload (autoload 'ffmpeg-transient "ffmpeg-transient" nil t)
(transient-define-prefix ffmpeg-transient (session)
  "Select an ffmpeg task, a preset, or a command from the history.
If you open this menu from the task menu with the key b, SESSION is
the session of the task menu.  Then the next task menu keeps the
values of that session, and \\`C-g' returns to the task menu."
  ["Tasks"
   (:info "Current settings go to the next task.  C-g: return to previous menu."
          :if (lambda () (transient-scope 'ffmpeg-transient)))
   ("c" "Convert" ffmpeg-transient-convert :transient transient--do-exit)
   ("s" "Scale" ffmpeg-transient-scale :transient transient--do-exit)
   ("t" "Trim" ffmpeg-transient-trim :transient transient--do-exit)
   ("a" "Extract audio" ffmpeg-transient-extract-audio :transient transient--do-exit)
   ("u" "Extract subtitles" ffmpeg-transient-extract-subtitles
    :transient transient--do-exit)]
  ["Saved"
   ("p" "Apply preset" ffmpeg-transient-apply-preset :transient transient--do-exit)
   ("h" "History" ffmpeg-transient-open-history :transient transient--do-exit)
   ("y" "Copy preset for config" ffmpeg-transient-copy-preset-for-config)]
  ["Setup"
   ("g" "Read ffmpeg capabilities again" ffmpeg-transient-caps-refresh)]
  (interactive (list (transient-scope 'ffmpeg-transient-menu)))
  (transient-setup 'ffmpeg-transient nil nil :scope session))

(provide 'ffmpeg-transient)
;;; ffmpeg-transient.el ends here
