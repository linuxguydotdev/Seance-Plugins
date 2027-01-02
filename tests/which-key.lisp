;;;; Check the which-key layout without opening a window.
;;;; sbcl --load path/to/Seance/load.lisp --load tests/which-key.lisp

(in-package :seance)

(load-quietly (merge-pathnames "../which-key.lisp" *load-truename*))

(defun check (description result)
  (unless result (error "Failed: ~A" description))
  (format t "~&ok  ~A~%" description))

(let ((*which-key-max-height* 3)
      (*which-key-column-width* 10)
      (lines '("a" "b" "c" "d" "e")))
  (check "Two columns with a two-character gap"
         (equal (multiple-value-list (which-key-layout lines 22 10))
                (list lines 3 12)))
  (check "A narrow window respects the row limit"
         (equal (which-key-layout lines 21 10) '("a" "b" ("+3 more" nil t))))
  (check "A short window counts the binding displaced by the notice"
         (equal (which-key-layout lines 22 2) '("a" "b" "c" ("+2 more" nil t))))
  (check "Columns share spare space"
         (= 15 (nth-value 2 (which-key-layout lines 28 10))))
  (check "No room or no keys draws nothing"
         (and (null (which-key-layout lines 22 0))
              (null (which-key-layout lines 1 3))
              (null (which-key-layout nil 22 3)))))
