;;;; which-key.lisp — after the first key of a sequence such as Cmd-J, show the
;;;; keys that can follow. *which-key-delay* is how long it waits.

(in-package :seance)

(defvar *which-key-delay* 0.4 "Seconds to wait before showing the keys.")
(define-window-variable *which-key-map* nil "The pending keymap on the last frame.")
(define-window-variable *which-key-since* 0 "When that keymap became pending.")

(defun which-key-line (key binding)
  (if (hash-table-p binding)
      (format nil "~10A ~24A ~@[~A~]" key (format nil "+~D more" (hash-table-count binding))
              (keymap-description binding))
      (format nil "~10A ~24A ~A" key (string-downcase binding)
              (command-summary binding))))

(defun which-key-lines (keymap)
  (sort (loop for key being the hash-keys of keymap using (hash-value binding)
              collect (which-key-line key binding))
        #'string<))

(defun draw-which-key (lines)
  (let* ((height (* (length lines) *cell-height*))
         (top (- (bar-y) height)))
    (draw-rectangle 0 top (window-width) height *bar-background*)
    (loop for line in lines
          for y from top by *cell-height*
          do (draw-text line *padding* y *bar-foreground*))))

(defun which-key ()
  (unless (eq *pending-keymap* *which-key-map*)
    (setf *which-key-map* *pending-keymap*
          *which-key-since* (now)))
  (when (and *pending-keymap*
             (> (- (now) *which-key-since*) *which-key-delay*))
    (draw-which-key (which-key-lines *pending-keymap*))))

(add-hook *frame-hook* 'which-key)
