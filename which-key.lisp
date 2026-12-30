;;;; which-key.lisp — after the first key of a sequence such as Cmd-J, show the
;;;; keys that can follow. *which-key-delay* is how long it waits.
;;;;
;;;; Each key has the label that was written for it: a command's :LABEL, or the
;;;; :DESCRIPTION given with the key. Without one, it's the command's name in a dimmer color.

(in-package :seance)

(defvar *which-key-delay* 0.4
  "Seconds to wait after the first key of a sequence before showing the keys that can follow.

With 0 they show at once. If you type the rest of the sequence sooner than this, they don't
show at all. It's read on every frame, so a change works right away.")

(define-window-variable *which-key-map* nil
  "The keymap that was pending on the last frame, or NIL. WHICH-KEY compares it with
*PENDING-KEYMAP* to see when a sequence starts or goes on.")

(define-window-variable *which-key-since* 0
  "When *WHICH-KEY-MAP* became pending, as a time from NOW.")

(defun which-key-lines (keymap)
  "What to show about KEYMAP: a list of (key text written), sorted by key. WRITTEN is NIL if
nobody wrote a label, and TEXT is then a command's name or the expression the key runs."
  (sort (loop for key being the hash-keys of keymap using (hash-value binding)
              collect (cons key (multiple-value-list
                                 (binding-text binding (key-label keymap key)))))
        #'string< :key #'first))

(defun draw-which-key (lines)
  "Draw LINES, from WHICH-KEY-LINES, in a panel above the bottom bar of the current window.
Text that nobody wrote is dimmer. Call it only while drawing, as from *FRAME-HOOK*."
  (let* ((height (* (length lines) *cell-height*))
         (top (- (bar-y) height))
         (dim (mix *bar-foreground* *bar-background* 0.45)))
    (draw-rectangle 0 top (window-width) height *bar-background*)
    (loop for (key text written) in lines
          for y from top by *cell-height*
          do (draw-text key *padding* y *bar-foreground*)
             (draw-text text (+ *padding* (* 11 *cell-width*)) y
                        (if written *bar-foreground* dim)))))

(defun which-key ()
  "Show the keys that can follow, once a sequence has waited *WHICH-KEY-DELAY* seconds.

This is on *FRAME-HOOK*, so it runs each time a window is drawn, with that window current.
To turn which-key off without restarting: (remove-hook *frame-hook* 'which-key)."
  (unless (eq *pending-keymap* *which-key-map*)
    (setf *which-key-map* *pending-keymap*
          *which-key-since* (now)))
  (when *pending-keymap*
    (let ((left (- (+ *which-key-since* *which-key-delay*) (now))))
      (if (plusp left)
          (redraw left)                 ; nothing else may happen in the meantime
          (draw-which-key (which-key-lines *pending-keymap*))))))

(add-hook *frame-hook* 'which-key)
