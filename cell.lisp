;;;; cell.lisp --- voice-input: the package this cell's definitions read in.
;;;;
;;;; Written by new-cell. The cell's code is voice-input.lisp beside it, in
;;;; (in-package #:marzv1one-voice-input); a (define-cell voice-input ...) there declares its
;;;; commands, tools and settings: (help :cells).

(defpackage #:marzv1one-voice-input
  (:use #:cl #:nodecode.kernel #:nodecode.evolved))

(in-package #:marzv1one-voice-input)

(define-peripheral voice-input :not-running t)
