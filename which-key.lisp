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

(defvar *which-key-max-height* 10 "Maximum number of rows of keys.")
(defvar *which-key-column-width* 40 "Preferred minimum column width in characters.")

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

(defun which-key-layout (lines width available-rows)
  "Return the visible lines, rows per column and column stride in characters."
  (let* ((count (length lines))
         (columns (min count (max 1 (floor (+ width 2)
                                           (+ 2 (max 2 *which-key-column-width*))))))
         (limit (min available-rows *which-key-max-height*)))
    (when (and (plusp columns) (plusp limit) (>= width 2))
      (let* ((rows (min limit (ceiling count columns)))
             (used (ceiling (min count (* rows columns)) rows))
             (stride (floor (+ width 2) used))
             (capacity (* rows used)))
        (values (loop for line in lines
                      for index below capacity
                      collect (if (and (> count capacity) (= index (1- capacity)))
                                  (list (format nil "+~D more" (- count index)) nil t)
                                  line))
                rows stride)))))

(defun draw-which-key (lines)
  "Draw columns above the bottom bar, dimming commands without a written label."
  (multiple-value-bind (visible rows stride)
      (which-key-layout lines (floor (- (window-width) (* 2 *padding*)) *cell-width*)
                        (floor (bar-y) *cell-height*))
    (when visible
      (let* ((height (* rows *cell-height*))
             (top (- (bar-y) height))
             (dim (mix *bar-foreground* *bar-background* 0.45))
             (width (- stride 2))
             (longest (loop for (key text) in visible when text maximize (length key)))
             (offset (max 3 (min 11 (1+ (or longest 0))))))
        (draw-rectangle 0 top (window-width) height *bar-background*)
        (loop for (key text written) in visible
              for index from 0
              for x = (+ *padding* (* (floor index rows) stride *cell-width*))
              for y = (+ top (* (mod index rows) *cell-height*))
              do (draw-text (shorten key (if text (min width (1- offset)) width))
                            x y *bar-foreground*)
                 (when (and text (>= (- width offset) 2))
                   (draw-text (shorten text (- width offset)) (+ x (* offset *cell-width*))
                              y (if written *bar-foreground* dim))))))))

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
