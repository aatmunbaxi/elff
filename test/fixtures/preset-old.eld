(("OPUS conversion" :description "Converts plain single-stream audio to opus" :task convert
  :global (("hide_banner") ("nostats") ("progress" . "pipe:1") ("n")) :inputs ((:opts nil :extra nil))
  :graph nil :outputs ((:file "{base}.opus" :maps ("0:v?" "0:a:0") :opts (("c:a" . "libopus"))
  :vfilters nil :afilters nil :extra nil))))
