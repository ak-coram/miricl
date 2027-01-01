(:emacs-rex (swank:eval-and-grab-output "(defun mirimacs-server-probe (value) \"A live probe.\" value)") "CL-USER" t 1)
(:emacs-rex (slynk:eval-and-grab-output "(mirimacs-server-probe 42)") "CL-USER" t 2)
(mirimacs-server-probe 42)
