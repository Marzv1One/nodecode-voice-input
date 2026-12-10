;;;; voice-input.lisp --- Dictate into the prompt: /voice start records the mic, /voice stop transcribes via an OpenAI-compatible audio model and appends the text
;;;;
;;;; The cell's code, in the package cell.lisp makes. Written as a file
;;;; (write-file, edit, or any editor): a write makes what changed live
;;;; and commits it. An eval defines live and keeps nothing.

(in-package #:marzv1one-voice-input)
