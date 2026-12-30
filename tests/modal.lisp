;;;; tests/modal.lisp — checks for the modal plugin. They need Seance's source and no
;;;; window:
;;;;
;;;;   sbcl --load path/to/Seance/load.lisp --load tests/modal.lisp

(in-package :seance)

(defvar *failures* 0)
(defvar *test-folder* (uiop:pathname-directory-pathname *load-truename*))
(load-quietly (merge-pathnames "../modal.lisp" *test-folder*))

(defmacro check (description form)
  `(let ((value (handler-case ,form
                  (error (condition) (format t "~&  ~A~%" condition) nil))))
     (format t "~&~:[FAIL~;ok  ~] ~A~%" value ,description)
     (unless value (incf *failures*))))

(defvar *test-clipboard* "")
(defun clipboard-text () *test-clipboard*)
(defun (setf clipboard-text) (text) (setf *test-clipboard* text))

(defvar *sent* "" "What went to the shell.")
(advise 'send-bytes 'test
        (lambda (original bytes)
          (declare (ignore original))
          (setf *sent* (concatenate 'string *sent* (map 'string 'code-char bytes)))))

(defun keys (keys)
  "Press KEYS, written as for DEFINE-KEY. Those of one character type it."
  (dolist (key (split-words keys))
    (let ((plain (= 1 (length key))))
      (cond ((string= key "SPC") (handle-key key :text " "))
            (plain (handle-key key :text key))
            ((eql 0 (search "C-" key))
             (handle-key key :text (subseq key 2) :modifiers '(:control)))
            (t (handle-key key :code (first (find key *special-keys* :key #'second
                                                                     :test #'equal))))))))

(defun text-terminal (lines &key (columns 40) (height 10))
  "A terminal that shows LINES, with the cursor at the end of the last one."
  (setf *sent* "")
  (open-terminal :shell nil :columns columns :lines height)
  (feed (format nil "~{~A~^~%~}" lines)))

(defun feed (text)
  (feed-terminal (sb-ext:string-to-octets
                  (with-output-to-string (out)
                    (loop for character across text
                          do (when (char= character #\Newline) (write-char #\Return out))
                             (write-char character out)))
                  :external-format :utf-8))
  (run-hook *output-hook* #())
  (update-screen))

(defun at () (update-screen) (modal-point))
(defun mode () (modal-mode (modal-state)))
(defun yanked (keys) (setf *test-clipboard* "") (keys keys) *test-clipboard*)

(defmacro with-shell ((&key busy (keys :emacs)) &body body)
  "Run BODY as if the terminal had a shell, with these KEYS, that's BUSY with a program."
  `(let ((*modal-shell-keys* ,keys))
     (setf (terminal-shell *terminal*) (make-instance 'shell :fd nil :pid 0))
     (advise 'shell-busy-p 'test (lambda (original shell) (declare (ignore original shell)) ,busy))
     (setf *sent* "")
     (unwind-protect (progn ,@body)
       (unadvise 'shell-busy-p 'test)
       (setf (terminal-shell *terminal*) nil))))

(defvar *text* '("(defun add (a b)" "  \"Add two-part numbers.\"" "  (+ a b))" ""
                 "last line, x.y" "$ echo hi"))

;;; Moving

(text-terminal *text*)
(keys "ESC")
(check "Escape goes to normal mode, at the cursor" (and (eq :normal (mode)) (equal '(5 9) (at))))
(check "gg goes to the top, and keeps the column" (progn (keys "g g") (equal '(0 9) (at))))
(check "0 and $" (and (progn (keys "0") (equal '(0 0) (at)))
                      (progn (keys "$") (equal '(0 15) (at)))))
(check "j after $ stays at line ends" (progn (keys "j") (equal '(1 24) (at))))
(check "j remembers the column over short lines"
       (progn (keys "0 l l l l j j j") (equal '(4 4) (at))))
(check "w stops at words, punctuation and empty lines"
       (progn (keys "g g 0")
              (equal '((0 1) (0 7) (0 11) (0 12) (0 14) (0 15) (1 2) (1 3))
                     (loop repeat 8 do (keys "w") collect (at)))))
(check "3w is w three times" (progn (keys "g g 0 3 w") (equal '(0 11) (at))))
(check "10l takes the 0 for the count" (progn (keys "0 1 0 l") (equal '(0 10) (at))))
(check "e and ge" (progn (keys "g g 0 e") (and (equal '(0 5) (at))
                                               (progn (keys "g e") (equal '(0 0) (at))))))
(check "b goes back over lines, and stops at an empty one"
       (progn (keys "4 j 0 b") (and (equal '(3 0) (at)) (progn (keys "b") (equal '(2 8) (at))))))
(check "W goes by spaces" (progn (keys "g g j 0 W W") (equal '(1 7) (at))))
(check "} goes to the empty line, and { back" (progn (keys "g g }") (and (equal '(3 0) (at))
                                                   (progn (keys "{") (equal '(0 0) (at))))))
(check "% finds the other bracket, over lines, both ways"
       (progn (keys "g g 0 %") (and (equal '(2 9) (at)) (progn (keys "%") (equal '(0 0) (at))))))
(check "f, t, ; and ," (progn (keys "g g 0 f d")
                              (and (equal '(0 1) (at))
                                   (progn (keys ";") (equal '(0 8) (at)))
                                   (progn (keys ",") (equal '(0 1) (at)))
                                   (progn (keys "t (") (equal '(0 10) (at))))))
(check "f then Escape forgets the f" (progn (keys "0 f ESC l") (equal '(0 1) (at))))
(check "you can't go below the text" (progn (keys "2 0 j") (equal 5 (first (at)))))
(check "H, M and L" (and (progn (keys "H") (= 0 (first (at)))) (progn (keys "L") (= 5 (first (at))))
                         (progn (keys "M") (= 2 (first (at))))))
(check "a key without a meaning doesn't reach the shell"
       (progn (keys "g g x") (and (search "isn't bound" (first *messages*)) (string= "" *sent*))))

;;; Yanking

(check "yy yanks the line" (equal (format nil "(defun add (a b)~%") (yanked "g g y y")))
(check "2yy and y2y yank two" (and (= 2 (count #\Newline (yanked "g g 2 y y")))
                                   (= 2 (count #\Newline (yanked "g g y 2 y")))))
(check "yw, ye and y$" (and (equal "add " (yanked "g g 0 w w y w")) (equal "add" (yanked "y e"))
                            (equal "add (a b)" (yanked "y $"))))
(check "yw at the end of a line stays in it" (equal ")" (yanked "g g $ y w")))
(check "yj yanks both lines" (= 2 (count #\Newline (yanked "g g y j"))))
(check "yG yanks to the end" (= 6 (count #\Newline (yanked "g g y G"))))
(check "yf and yt" (and (equal "(defun" (yanked "g g 0 y f n")) (equal "(defu" (yanked "y t n"))))
(check "yb leaves out where you are, and goes to the start"
       (and (equal "add " (yanked "g g 0 3 w y b")) (equal '(0 7) (at))))
(check "yiw, yaw and yiW" (and (equal "add" (yanked "g g 0 w w l y i w"))
                               (equal "add " (yanked "y a w"))
                               (equal "two-part" (yanked "j 0 f p y i W"))))
(check "yi\" and ya\"" (and (equal "Add two-part numbers." (yanked "0 y i \""))
                            (equal "\"Add two-part numbers.\"" (yanked "0 y a \""))))
(check "yi( and ya(" (and (equal "a b" (yanked "g g $ y i (")) (equal "(a b)" (yanked "g g $ h y a ("))))
(check "yi( works over lines" (eql 0 (search "defun add" (yanked "g g 0 l y i ("))))
(check "yip yanks the paragraph" (= 3 (count #\Newline (yanked "g g j y i p"))))
(check "y then something that isn't a motion does neither"
       (progn (keys "g g 0") (and (equal "" (yanked "y v")) (eq :normal (mode)))))
(check "a named register, and adding to it"
       (progn (setf *test-clipboard* "same")
              (keys "g g 0 l \" a y e w \" A y e")
              (and (equal "same" *test-clipboard*) (equal "defunadd" (gethash #\a *modal-registers*)))))

;;; Selecting

(check "v selects, y yanks and leaves" (and (equal "(defun" (yanked "g g 0 v e y"))
                                            (eq :normal (mode)) (equal '(0 0) (at))))
(check "v selects backwards, and o goes to the other end"
       (equal "add (" (yanked "g g 0 3 w v b o y")))
(check "V selects lines" (= 2 (count #\Newline (yanked "g g V j y"))))
(check "viw selects the word" (equal "defun" (yanked "g g 0 l v i w y")))
(check "Cmd-C copies the selection too"
       (progn (keys "g g 0 l v e") (call-command 'copy) (equal "defun" *test-clipboard*)))
(check "Escape leaves visual mode and then stays in normal"
       (progn (keys "ESC") (and (eq :normal (mode)) (null (modal-region (modal-state)))
                                (progn (keys "ESC") (eq :normal (mode))))))

;;; Searching

(defun search-for (key text)
  (keys key) (minibuffer-insert text) (handle-key "RET"))
(check "/ finds, n goes on and around, N goes back"
       (progn (keys "g g 0") (search-for "/" "add")
              (and (equal '(0 7) (at)) (progn (keys "n") (equal '(1 3) (at)))
                   (progn (keys "n") (equal '(0 7) (at))) (progn (keys "N") (equal '(1 3) (at))))))
(check "a capital matters" (progn (keys "g g 0") (search-for "/" "Add") (equal '(1 3) (at))))
(check "? searches up" (progn (keys "G") (search-for "?" "add") (equal '(1 3) (at))))
(check "* finds the word you're on" (progn (keys "g g 0 2 w * ") (equal '(1 3) (at))))
(check "looking for what isn't there stays put"
       (progn (keys "g g 0") (search-for "/" "zebra")
              (and (equal '(0 0) (at)) (search "isn't here" (first *messages*)))))

;;; Leader and other keys

(defcommand test-leader () "A test." (setf *sent* "leader"))
(define-key *leader-map* "z z" 'test-leader)
(check "Space is the leader key in normal mode"
       (progn (keys "SPC z z") (string= "leader" *sent*)))
(check "which-key sees the keys after it" (progn (keys "SPC") (eq *pending-keymap* *leader-map*)))
(keys "ESC")
(check "Escape after the leader key gives up on it" (and (null *pending-keymap*) (eq :normal (mode))))
(check "describe-key knows the keys of normal mode"
       (let ((found nil))
         (setf *read-key-function* (lambda (keys binding) (setf found (list keys binding))))
         (keys "j")
         (equal '("j" modal-down) found)))
(keys "i")
(check "i goes back to typing" (eq :insert (mode)))
(with-shell ()
  (keys "SPC j")
  (check "and then Space and j go to the shell" (string= " j" *sent*)))
(define-key *leader-map* "z" nil)

;;; Long output and the scrollback

(text-terminal (loop for i from 1 to 100 collect (format nil "line ~D" i)))
(keys "ESC")
(check "going up scrolls" (progn (keys "2 0 k") (and (equal '(79 6) (at)) (= 79 (modal-view)))))
(check "new output doesn't move the text you're on"
       (progn (feed (format nil "~%more~%and more"))
              (and (= 79 (first (at))) (= 79 (modal-view)))))
(check "yanking from the scrollback" (equal (format nil "line 1~%line 2~%") (yanked "g g 2 y y")))
(check "reading elsewhere puts the view back"
       (progn (keys "5 0 G 0") (let ((view (modal-view))) (yanked "y G") (= view (modal-view)))))
(check "Ctrl-D and Ctrl-U" (progn (keys "5 0 G C-d") (and (= 54 (first (at)))
                                                        (progn (keys "C-u") (= 49 (first (at)))))))
(check "zt puts the row at the top" (progn (keys "z t") (= 49 (modal-view))))
(check "the wheel takes you along" (progn (scroll-view -20) (= 38 (first (at)))))
(check "searching the scrollback" (progn (keys "G") (search-for "?" "line 7") (= 78 (first (at)))))
(check "a selection that's partly in view is drawn as far as it goes"
       (progn (keys "g g V G")
              (equal (list '(0 0) (list 9 39)) (modal-region-in-view (modal-view)))))
;; Enough to push the first lines out of a small scrollback.
(vt:set-scrollback (terminal-handle *terminal*) :bytes 100000000 :lines 5000)
(feed (format nil "~{~%old ~D~}" (loop for i below 8000 collect i)))
(flet ((here () (with-modal-text (modal-line-text (modal-here)))))
  (keys "ESC G 0 v")
  (let ((text (here)) (row (first (at))) (moved nil))
    (loop for i below 200
          until moved
          do (feed (format nil "~{~%new ~D~}" (loop for j below 10 collect (+ (* 10 i) j))))
             (setf moved (/= row (first (at)))))
    (check "you stay on your text when the scrollback overflows"
           (and moved (string= text (here)) (equal (at) (modal-anchor (modal-state))))))
  (keys "ESC G 2 k")
  (let ((text (here)))
    (resize-terminal 30 6 10 20)
    (update-screen)
    (check "and when the window changes size" (string= text (here)))))
(keys "ESC G i")
(check "typing goes back to the bottom" (zerop (scrolled-back)))

;;; Wrapped lines and wide characters

(text-terminal (list "0123456789abcdefghij KLMNO" "日本語 text") :columns 10)
(keys "ESC g g 0")
(check "a wrapped line is one line" (and (equal (format nil "0123456789abcdefghij KLMNO~%")
                                              (yanked "y y"))
                                       (progn (keys "$") (equal '(2 5) (at)))))
(check "searching finds text over a wrap" (progn (keys "g g 0") (search-for "/" "89ab")
                                               (equal '(0 8) (at))))
(check "l goes over a wide character at once" (progn (keys "G 0 l l") (equal '(3 4) (at))))
(check "and yanking gets it whole" (equal "日本語" (yanked "0 y i w")))

;;; Shells and programs with vi keys of their own

(text-terminal '("$ echo hello"))
(with-shell ()
  (keys "ESC b b i")
  (check "i takes the cursor to where you were in the line"
         (string= (format nil "~{~A~}" (loop repeat 10 collect (format nil "~C[D" #\Escape))) *sent*))
  (setf *sent* "")
  (keys "ESC I")
  (check "I sends Ctrl-A" (string= (string (code-char 1)) *sent*)))
(setf *test-clipboard* (format nil "ls~%"))
(with-shell ()
  (keys "ESC p")
  (check "p doesn't run what it pastes" (string= "ls" *sent*))
  (keys "i"))
(with-shell (:busy t)
  (keys "ESC")
  (check "a program gets its Escape" (and (eq :insert (mode)) (string= (string #\Escape) *sent*)))
  (keys "ESC")
  (check "and the next one too" (and (eq :insert (mode)) (= 2 (length *sent*))))
  (let ((*modal-escape* :always))
    (keys "ESC")
    (check "unless you want it always" (eq :normal (mode)))
    (keys "i")
    (feed (format nil "~C[?1049h" #\Escape))
    (keys "ESC")
    (check "but vim gets it even then" (eq :insert (mode)))
    (call-command 'modal-normal)
    (check "the command works in vim" (eq :normal (mode)))
    (feed (format nil "~C[?1049l" #\Escape))
    (check "and leaving vim goes back to typing" (eq :insert (mode)))
    (keys "ESC")
    (feed (format nil "~C[?1049h" #\Escape))
    (check "as does vim opening" (eq :insert (mode)))
    (feed (format nil "~C[?1049l" #\Escape))))
(with-shell (:keys :vi)
  (keys "ESC")
  (check "a shell with vi keys gets the first Escape"
         (and (eq :insert (mode)) (string= (string #\Escape) *sent*)))
  (keys "b ESC")
  (check "and works as always after it" (and (eq :insert (mode)) (= 3 (length *sent*))))
  (keys "ESC")
  (check "a second one goes to normal mode" (and (eq :normal (mode)) (= 3 (length *sent*))))
  (setf *sent* "")
  (keys "i")
  (check "i also takes the shell out of its command mode" (string= "a" *sent*))
  (setf *sent* "")
  (keys "ESC ESC p")
  (check "pasting does too, so text isn't taken for commands"
         (string= (format nil "~Cals" #\Escape) *sent*))
  (setf *sent* "")
  (keys "i x")
  (check "once" (string= "x" *sent*))
  (setf *sent* "")
  (keys "ESC ESC C-c i x")
  (check "Ctrl-C is a new line for the shell"
         (string= (format nil "~C~Cx" #\Escape (code-char 3)) *sent*))
  (setf *sent* "")
  (keys "ESC ESC A")
  (check "A is the shell's own A" (string= (format nil "~CA" #\Escape) *sent*)))

(uiop:with-temporary-file (:pathname file)
  (flet ((guess (&rest lines)
           (with-open-file (out file :direction :output :if-exists :supersede)
             (format out "~{~A~%~}" lines))
           (advise 'modal-shell-files 'test (lambda (original) (declare (ignore original))
                                              (list file)))
           (unwind-protect (modal-guess-shell-keys) (unadvise 'modal-shell-files 'test))))
    (let ((*shell* "/bin/bash"))
      (check "the shell's configuration says which keys it has"
             (and (eq :vi (guess "set -o vi")) (eq :emacs (guess "# set -o vi"))
                  (eq :emacs (guess "bindkey -v" "bindkey -e")) (eq :emacs (guess "")))))))

;;; Help

(check "every key runs a real command, and has a description"
       (loop for map in (list *modal-normal-map* *modal-visual-map* *modal-operator-map*)
             always (loop for (nil . binding) in (keymap-bindings map "" t)
                          always (if (hash-table-p binding)
                                     (keymap-description binding)
                                     (and (member binding *commands*)
                                          (string/= "" (command-summary binding)))))))
(let ((missing (remove-if-not (lambda (entry)
                                (member (search "MODAL-" (symbol-name (first entry))) '(0 1)))
                              (undocumented))))
  (format t "~{  ~(~A~)~%~}" missing)
  (check "everything has a docstring, and every command a label and more than a summary"
         (and (null missing)
              (loop for name in *commands*
                    always (or (not (eql 0 (search "MODAL-" (symbol-name name))))
                               (let ((lines (uiop:split-string (documentation name 'function)
                                                               :separator '(#\Newline))))
                                 (and (<= (length (command-label name)) 28)
                                      (char= #\. (char (first lines) (1- (length (first lines)))))
                                      (string= "" (second lines))
                                      (every (lambda (line) (<= (length line) 95)) lines))))))))
(check "help lists the keys of normal mode"
       (and (search "<normal> y" (help-text 'modal-yank))
            (search "<after y> i w" (help-text 'modal-inner-word))
            (search "this yanks" (help-text 'modal-down))))
(load-quietly (merge-pathnames "../which-key.lisp" *test-folder*))
(check "which-key shows what was written, and otherwise the command's name"
       (let ((map (make-keymap)))
         (define-keys map "b" 'modal-yank "a" 'modal-yank :description "Mine" "c" 'no-label)
         (equal '(("a" "Mine" t) ("b" "Yank" t) ("c" "no-label" nil)) (which-key-lines map))))
(check "which-key has docs for everything"
       (notany (lambda (entry) (search "WHICH-KEY" (symbol-name (first entry)))) (undocumented)))
(check "the list of keys opens" (progn (call-command 'modal-help) (prog1 *help* (setf *help* nil))))
(check "loading the plugin again changes nothing"
       (progn (load-quietly (merge-pathnames "../modal.lisp" *test-folder*))
              (text-terminal *text*) (keys "ESC g g 0 w") (equal '(0 1) (at))))

(format t "~&~:[~D failed~;All passed~]~%" (zerop *failures*) *failures*)
(finish-output)
(sb-ext:exit :code (if (zerop *failures*) 0 1) :abort t)
