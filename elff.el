;;; elff.el --- Build ffmpeg commands from transient menus  -*- lexical-binding: t; -*-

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
;; - Type M-x elff to open the main menu.  The command `elff-convert'
;;   opens the same menu.
;; - Type M-x elff-extract-audio or M-x elff-extract-subtitles to open
;;   the main menu with a command that writes one stream to a file.
;;
;; In Dired, the menu works on the marked files.  If no file has a mark,
;; it works on the file at point.  With more than one file, the commands
;; run one at a time.  The buffer "*ffmpeg queue*" shows their status.
;;
;; The main menu has a stream table.  It has one row for each stream of
;; the output, and one default row for each stream type.  Type the key
;; of a row to open the submenu of that stream.  There you change the
;; encoder, the quality, the filters, the tags, and the flags of the
;; stream.  The submenu of a default row sets the values that every
;; stream of that type uses.  The submenus work on one stream at a
;; time.
;;
;; The other keys of the main menu set the container, the output name,
;; and the trim times.  Type I to add outside input files, for example
;; a commentary track or a metadata file, and to remove them.  A name
;; with {base} gives each file of a batch its own outside file.  Type M
;; to edit the title, the tags, and the chapters.  Type RET to run the
;; command.  Type e to edit the command before it runs.  An edited
;; command runs exactly as you typed it.
;;
;; With more than one file, the header of the menu shows how many files
;; differ from the stream table.  Type L to see which files differ and
;; how.
;;
;; Type G to edit the filter graph (-filter_complex).  The graph menu
;; shows the pads of the graph in a column at the left.  Each filter
;; output that no filter uses goes to the output file.  It takes the
;; place of its source stream.  The user option `elff-filter-check'
;; runs a quick ffmpeg check of the filters.  The menu header shows the
;; result.
;;
;; Type S in the menu to save a preset.  Type p to apply a preset.  Type
;; h to open a command from the history.  The presets file is the value
;; of `elff-presets-file'.  You can also write presets in
;; the user option `elff-presets'.  Type y in the menu, or use the
;; command `elff-copy-preset-for-config', to copy a preset in the form
;; for that option.
;;
;; To keep the command history between sessions, add
;; `elff-history' to `savehist-additional-variables'.

;;; Code:

(require 'transient)
(require 'elff-custom)
(require 'elff-model)
(require 'elff-render)
(require 'elff-caps)
(require 'elff-probe)
(require 'elff-data)
(require 'elff-text)
(require 'elff-complete)
(require 'elff-streams)
(require 'elff-tasks)
(require 'elff-graph)
(require 'elff-check)
(require 'elff-apply)
(require 'elff-run)
(require 'elff-store)
(require 'elff-menu)
(require 'elff-filter-menu)
(require 'elff-stream-menu)
(require 'elff-file-menu)
(require 'elff-batch)

;;;###autoload (autoload 'elff "elff" nil t)

;;;###autoload (autoload 'elff-convert "elff" nil t)
(defalias 'elff-convert #'elff
  "Open the main menu to convert files.
This is another name for `elff'.")

(defun elff--open-extract (preset)
  "Open the main menu on the files of the current buffer.
PRESET is a function that takes the media of a file and returns the
command to use.  The command comes from the media of the first file."
  (let ((files (elff--context-files)))
    (elff-menu-open files (funcall preset (elff-probe (car files))))))

;;;###autoload
(defun elff-extract-audio ()
  "Open the main menu to write the first audio stream of a file to a file."
  (interactive)
  (elff--open-extract #'elff-preset-extract-audio))

;;;###autoload
(defun elff-extract-subtitles ()
  "Open the main menu to write the first subtitle stream of a file to a file."
  (interactive)
  (elff--open-extract #'elff-preset-extract-subtitles))

(provide 'elff)
;;; elff.el ends here
