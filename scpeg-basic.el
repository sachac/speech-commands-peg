;;; -*- lexical-binding: t -*-

;; [[file:README.org::*Emacs: More steps towards parsing voice commands with peg.el][Emacs: More steps towards parsing voice commands with peg.el:8]]
(require 'scpeg-core)
(scpeg-defun up ("up" number)
	"Go up NUMBER lines."
	(forward-line (- number)))
(scpeg-defun down-paragraph ("down" number "paragraph")
	"Go down NUMBER paragraphs."
	:depth -10
	(forward-paragraph number))
(scpeg-defun down ("down" number)
	"Go down NUMBER lines."
	(forward-line number))
(sc-voice-defun up-paragraphs ("up" number "paragraph")
	"Go up NUMBER paragraphs."
	:depth -10
	(forward-paragraph (- number)))

;; (scpeg-run "up 5")
;; (scpeg-run "up 42")
;; (scpeg-run "up ten")
;; (scpeg-run "down 2 paragraphs")
;; (scpeg-run "up 2 paragraphs")
;; (scpeg-run "down six")
(provide 'scpeg-basic)
;; Emacs: More steps towards parsing voice commands with peg.el:8 ends here
