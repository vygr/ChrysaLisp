;SPDX-FileCopyrightText: 2026 Anthony Green <green@moxielogic.com>
;SPDX-License-Identifier: GPL-3.0-or-later
;;;; Common Lisp, for SBCL, not ChrysaLisp: how the recordings of sounds/ and
;;;; the beds of score/ were made, by Low Water's own synthesiser,
;;;; src/audio.lisp of https://github.com/atgreen/low-water, at
;;;; d20268a107d0cc184e0ab6665d10a6e841e2e532:
;;;;
;;;;	sbcl --non-interactive --load render.cl path/to/low-water/ path/to/out/
;;;;
;;;; out/ is to have a folder fx/ and a folder bed/. The files are 48 kHz;
;;;; CREDITS.md has what was then done to them.

(require :asdf)
(setf sb-impl::*default-external-format* :utf-8)
(defvar *args* (last sb-ext:*posix-argv* 2))

;;; the threads the game's mixer has and this has no need of
(defpackage :bordeaux-threads (:nicknames :bt) (:use :cl)
  (:export #:make-lock #:with-lock-held #:make-thread #:thread-alive-p #:join-thread))
(in-package :bordeaux-threads)
(defun make-lock (&optional name) name)
(defmacro with-lock-held ((lock) &body body) (declare (ignore lock)) `(progn ,@body))
(defun make-thread (function &key name) (declare (ignore function name)))
(defun thread-alive-p (thread) (declare (ignore thread)))
(defun join-thread (thread) thread)

(in-package :cl-user)
(push (pathname (first *args*)) asdf:*central-registry*)
(dolist (file '("game" "progress" "audio"))
  (load (compile-file (format nil "~Asrc/~A.lisp" (first *args*) file)
                      :output-file (format nil "~A~A.fasl" (second *args*) file))))

(in-package :low-water)

(defun save-wav (name pcm channels)
  (with-open-file (out (format nil "~A~A.wav" (second cl-user::*args*) name)
                       :direction :output :if-exists :supersede :element-type '(unsigned-byte 8))
    (flet ((le (value bytes) (dotimes (i bytes) (write-byte (ldb (byte 8 (* 8 i)) value) out)))
           (tag (text) (loop for c across text do (write-byte (char-code c) out))))
      (let ((size (* 2 (length pcm))))
        (tag "RIFF") (le (+ 36 size) 4) (tag "WAVEfmt ") (le 16 4) (le 1 2) (le channels 2)
        (le +sample-rate+ 4) (le (* 2 channels +sample-rate+) 4) (le (* 2 channels) 2) (le 16 2)
        (tag "data") (le size 4)
        (loop for sample across pcm do (le (ldb (byte 16 0) sample) 2))))))

(maphash (lambda (kind effect)
           (loop for sound across (effect-variants effect) for i from 1
                 do (save-wav (format nil "fx/~A_~D" (substitute #\_ #\- (string-downcase kind)) i)
                              (sound-data sound) (sound-channels sound))))
         *effects*)
(loop for (name data) in (list (list "rig_hum" *rig-hum*) (list "rig_beam" *rig-beam*) (list "roar" *main-roar*))
      do (save-wav (format nil "fx/~A" name) (to-pcm16 data) 1))
;; the theme of number 4 is not used, and has the service lock's
(loop for bed across *ambience* for i from 0
      unless (= i 4) do (save-wav (format nil "bed/bed_~D" i) bed 2))
(save-wav "bed/under" (to-pcm16 *underwater*) 2)
