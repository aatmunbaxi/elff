;;; elff-custom.el --- User options for elff  -*- lexical-binding: t; -*-

;; This file is not part of GNU Emacs.

;;; Commentary:

;; This file defines the customization group and the user options.
;; It also gives a helper that finds the ffmpeg and ffprobe programs.

;;; Code:

(defgroup elff nil
  "Build and run ffmpeg commands from transient menus."
  :group 'multimedia
  :prefix "elff-")

(defcustom elff-ffmpeg-program "ffmpeg"
  "The name or path of the ffmpeg program."
  :type 'string)

(defcustom elff-ffprobe-program "ffprobe"
  "The name or path of the ffprobe program."
  :type 'string)

(defcustom elff-preview-program "mpv"
  "The name or path of the program that plays the input file.
The preview command of the menu uses this program.  If the program is
mpv, the preview starts and stops at the trim times."
  :type 'string)

(defcustom elff-presets nil
  "User-defined presets.

Each element is one preset.  A preset has this form:

  (NAME :description DESCRIPTION . COMMAND-PLIST)

NAME is a string that completion shows.  DESCRIPTION is a string or
nil.  COMMAND-PLIST is the rest of the list.  It is a plist with these
keys:

  :global   An option alist for the global options.
  :inputs   A list of input plists.
  :graph    A list of chain plists for the filter graph, or nil.
  :outputs  A list of output plists.  Use one output.

An option alist is an ordered list of (NAME . VALUE).  NAME is the
option name without the dash, for example \"c:v\".  VALUE is a string.
A nil VALUE gives a flag with no value, for example (\"an\").

An input plist has the keys :file, :kind, :opts, and :extra.  :opts is
an option alist.  The options come before \"-i\".  :extra is a list of
more argument strings.

The first input plist has no :file.  The menu adds the file that you
select.  Thus the first input plist applies to each file of a batch.

Each other input plist is an outside input, for example a commentary
track.  Its :file is a name pattern or a fixed path.  The pattern can
use the same tokens as the output name.  Thus \"{base}.m4a\" gives
each file of a batch its own outside file.  :kind is `media', `image',
or `metadata'.  Nil means `media'.

An output plist can have these keys:

  :file         The output name pattern, for example
                \"{base}-small.mp4\".  The tokens are {base}, {ext},
                {dir}, and {n}.
  :opts         An option alist for the output options.
  :streams      A list of stream entries.  See the commentary of
                elff-streams.el.
  :drop-others  A list of stream types.  The output drops each
                stream of these types that has no entry.
  :vfilters     The default video filter chain.
  :afilters     The default audio filter chain.
  :tags         An alist of (KEY . VALUE) for the file metadata.
  :strip        Non-nil means the output does not keep the metadata
                of the input.
  :chapters     The symbol `keep' or `drop'.  Nil means `keep'.
  :extra        A list of more argument strings.

If an output has no key :streams, elff selects the first video stream,
the first audio stream, and the first subtitle stream of the input, like
ffmpeg does.  Elff can drop a selected stream that the container cannot
hold.

A filter chain is a list of filters.  A filter is (NAME . ARGS).  ARGS
is an ordered alist of (KEY . VALUE).  A nil KEY gives a positional
value.  For example, this filter gives \"scale=w=-2:h=720\":

  (\"scale\" (\"w\" . \"-2\") (\"h\" . \"720\"))

A chain plist of the graph has the keys :in, :out, and :filters.
:in and :out are lists of pad labels.  See the commentary of
elff-graph.el.

A key that a plist does not have gives the value nil.  This example
encodes the video with libx264 at a height of 720 pixels:

  ((\"Small H.264\"
    :description \"H.264, 720p, CRF 23\"
    :inputs ((:opts nil))
    :outputs ((:file \"{base}-720p.mp4\"
               :opts ((\"c:v\" . \"libx264\") (\"crf\" . \"23\"))
               :vfilters ((\"scale\" (\"w\" . \"-2\") (\"h\" . \"720\")))))))

To get the text of a preset that you saved from the menu, use the
command `elff-copy-preset-for-config'."
  :type '(repeat sexp))

(defcustom elff-presets-file
  (locate-user-emacs-file "elff/presets.eld")
  "The file that holds the presets saved from the `elff' menu."
  :type 'file)

(defcustom elff-history-length 50
  "The maximum number of commands to keep in the history."
  :type 'natnum)

(defcustom elff-filter-check t
  "Non-nil means the menus run the filter check by themselves.
The check runs ffmpeg on the input file with no output.  It shows
errors in the filter options before you run the command."
  :type (quote boolean))

(defcustom elff-wrap-command t
  "Non-nil means a long command in the menu header shows on more lines.
The lines fit the width of the frame.  A line breaks between arguments
if possible.  An argument that is too long, such as a long path, breaks
after a \"/\".  The copy command and the edit buffer always show the
command on one line."
  :type 'boolean)

(defcustom elff-filter-check-timeout 5
  "The number of seconds to wait for the filter check."
  :type (quote number))

(defun elff--program (var)
  "Return the absolute path of the program in the variable VAR.
Signal a `user-error' if Emacs cannot find the program."
  (let ((name (symbol-value var)))
    (or (and (stringp name) (executable-find name))
        (user-error "Emacs cannot find the program %s.  Set the variable %s"
                    name var))))

(provide 'elff-custom)
;;; elff-custom.el ends here
