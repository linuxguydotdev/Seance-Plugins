;;;; modal.lisp — vim's modes for the terminal, softly: you type as always until you press
;;;; Escape at the prompt. Then vim's keys move, select and yank, also in the scrollback,
;;;; and Space is the leader key. i goes back to typing. Vim itself keeps its Escape, and so
;;;; does a shell with vi keys: there, press it twice.
;;;;
;;;; It only reads what's on screen, so there's no deleting or changing. The keys are at
;;;; the end of this file, in ordinary keymaps.

(in-package :seance)

;;; ---------------------------------------------------------------------------
;;; Settings

(defvar *modal-escape* :prompt
  "When Escape goes to normal mode: :PROMPT, :ALWAYS or NIL.

:PROMPT is while the shell waits for a command, so that programs it runs get their Escape.
:ALWAYS is also while they run, except for those that have the whole screen, such as vim.
With NIL, only the command MODAL-NORMAL does, which is on Escape after the leader key.")

(defvar *modal-shell-keys* :guess
  "The keys your shell edits its line with: :VI, :EMACS, or :GUESS to find out.

It's :VI after bindkey -v or set -o vi, and :EMACS is what shells have if you don't choose.
With :VI, the first Escape goes to the shell, and a second one right after it to normal
mode. :GUESS looks in the shell's configuration, with MODAL-GUESS-SHELL-KEYS.")

(defvar *modal-clipboard* t
  "Whether y copies to the clipboard, and p pastes from it.

NIL keeps what you yank inside Seance. A register that you name first is used either way,
and + and * are always the clipboard.")

(defvar *modal-word-characters* "_"
  "What's part of a word besides letters and digits, as a string.

Set it to \"_-./~\" to have w and iw take in whole file names. What's in neither is
punctuation, which makes words of its own.")

;;; ---------------------------------------------------------------------------
;;; What there is to remember. The mode and the point belong to a buffer. A place is
;;; (row column), and rows count from the top of the scrollback, so that a place stays on
;;; its text when the view scrolls. Once the scrollback is full, new output takes rows off
;;; the top, and MODAL-FOLLOW-MARK corrects the places.

(defclass modal-state ()
  ((mode :initform :insert :accessor modal-mode
         :documentation ":INSERT, :NORMAL, :VISUAL or :VISUAL-LINE.")
   (point :initform nil :accessor modal-place
          :documentation "Where you are, or NIL to be wherever the shell's cursor is.")
   (mark :initform nil :accessor modal-mark
         :documentation "Libghostty-vt's reference to the point, which stays on its text.")
   (anchor :initform nil :accessor modal-anchor :documentation "Where the selection began.")
   (region :initform nil :accessor modal-region
           :documentation "The selection's first and last place, or NIL.")
   (full-screen :initform nil :accessor modal-full-screen
                :documentation "Whether a program such as vim had the screen when this began.")
   (shell-waits :initform nil :accessor modal-shell-waits
                :documentation "True if our Escape left the shell in its own vi command mode.")
   (goal :initform nil :accessor modal-goal
         :documentation "The column that j and k try to stay in, or :END after $."))
  (:documentation "The mode of one buffer, and where you are in it.

The function of the same name returns the one of a terminal. A place is (row column), and
rows count from the top of the scrollback, so that a place stays on its text when the view
scrolls."))

(defvar *modal-states* (make-hash-table :test 'eq :weakness :key :synchronized t)
  "The MODAL-STATE of each terminal that has one, as a table.

One that's gone from *TERMINALS* goes from here as well: see MODAL-CLOSE.")

(defun modal-state (&optional (terminal *terminal*))
  "The MODAL-STATE of TERMINAL, or of the current one. It's made if there isn't one yet.

A new one is in insert mode, where you type as always."
  (or (gethash terminal *modal-states*)
      (setf (gethash terminal *modal-states*) (make-instance 'modal-state))))

(defun modal-insert-p ()
  "Whether you type as always in the current terminal, and vim's keys don't work.

That's insert mode, which every buffer starts in."
  (eq :insert (modal-mode (modal-state))))

(defun modal-visual-p ()
  "Whether you're selecting text in the current terminal, by characters or by lines.

That's visual mode. A selection made with the mouse isn't one."
  (member (modal-mode (modal-state)) '(:visual :visual-line)))

;;; What you've typed of a command that isn't complete yet, such as "a3y

(define-window-variable *modal-count* nil
  "The number typed before a command, or NIL if there wasn't any.

MODAL-DIGIT builds it up, and it's gone after the command. Use MODAL-COUNT to read it in a
motion, because after y there can be two.")

(define-window-variable *modal-register* nil
  "The register named with \", as a character, or NIL.

It counts for one command. NIL stands for the register that y and p use by themselves.")

(define-window-variable *modal-operator* nil
  "True after y, until a motion or a text object says what to yank.

MODAL-MOVE looks at it to decide whether to go somewhere or to yank up to there. y is the
only operator.")

(define-window-variable *modal-operator-count* nil
  "The number that was typed before y, or NIL.

In 2y3w it's 2, while *MODAL-COUNT* is 3. MODAL-COUNT multiplies them.")

(define-window-variable *modal-reader* nil
  "A function that gets the next character that's typed, or NIL.

It's set after f, for example, or after \". MODAL-READ-CHARACTER sets it, and it's only for
one character.")

(define-window-variable *modal-unfinished* nil
  "True if the key that was just handled needs more keys after it.

MODAL-HANDLE-KEY sets it to NIL before each key. If it still is afterwards, the command is
complete, and MODAL-FORGET drops the count and the register.")

(define-window-variable *modal-escaped* nil
  "The terminal whose shell got the last key, if that was Escape, or NIL.

With vi keys in the shell, the second Escape in a row goes to normal mode, and this is how
that's known.")

(defun modal-forget ()
  "Drop what's been typed of a command that isn't complete, such as \"a3y.

It clears the count, the register, y and whatever waits for a character. The mode and the
selection stay."
  (setf *modal-count* nil *modal-register* nil *modal-operator* nil
        *modal-operator-count* nil *modal-reader* nil *modal-unfinished* nil))

(defun modal-count ()
  "How many times to do a command: the number typed before it, or 1.

After y, it's multiplied with the number before that, so 2y3w is six words. *MODAL-COUNT* is
NIL if nothing was typed, for commands where that makes a difference."
  (* (or *modal-count* 1) (or *modal-operator-count* 1)))

(defun modal-read-character (function)
  "Call FUNCTION with the next character that's typed.

It returns right away. A key that doesn't type anything, such as Escape, drops the command
instead. The commands f, t and \" work this way."
  (setf *modal-reader* function *modal-unfinished* t))

;;; ---------------------------------------------------------------------------
;;; Reading text, also where it's scrolled out of view. Seance's cells only hold what's in
;;; view, so this scrolls to the rows it needs, copies them, and scrolls back before
;;; anything is drawn. A command keeps what it has read until it's done.

(defclass modal-text ()
  ((offset :initarg :offset :accessor modal-text-offset
           :documentation "The first row to have in view when the command is done.")
   (scrolled :initform nil :accessor modal-text-scrolled
             :documentation "True if the view was scrolled to read something, so it has to
go back.")
   (total :initarg :total :reader modal-text-total
          :documentation "How many rows there are, with the scrollback.")
   (visible :initarg :visible :reader modal-text-visible
            :documentation "How many rows are in view.")
   (cursor :initarg :cursor :reader modal-text-cursor
           :documentation "The place of the shell's cursor when the command began, or NIL.")
   (last-row :initform nil :accessor modal-text-last-row
             :documentation "What MODAL-LAST-ROW found, or NIL if it hasn't looked yet.")
   (rows :initform (make-hash-table) :reader modal-text-rows
         :documentation "Row number to (cells . wrapped)."))
  (:documentation "What a command has read of the terminal so far.

Seance's cells only hold what's in view. To read other rows, a command scrolls there, copies
them to this, and scrolls back before anything is drawn. WITH-MODAL-TEXT makes one, and
MODAL-ROW reads from it."))

(defvar *modal-text* nil
  "The MODAL-TEXT of the command that's running, or NIL outside of WITH-MODAL-TEXT.

While it's there, MODAL-VIEW and MODAL-SCROLL-TO go by it, and not by the real view, which
can be somewhere else for a moment.")

(defmacro with-modal-text (&body body)
  "Run BODY, in which MODAL-ROW and what's built on it can read any row, and return its value.

What's read is kept until BODY is done, and then the view goes to where it should be. Inside
another WITH-MODAL-TEXT, it uses the same text. The motions and text objects have this
around them already."
  `(call-with-modal-text (lambda () ,@body)))

(defun call-with-modal-text (function)
  "Call FUNCTION, which takes no arguments, as WITH-MODAL-TEXT runs its body.

This is the function that the macro expands to."
  (if *modal-text*
      (funcall function)
      (multiple-value-bind (offset total visible) (modal-view)
        (let ((*modal-text* (make-instance 'modal-text :offset offset :total total
                                                       :visible visible
                                                       :cursor (modal-cursor))))
          (unwind-protect (funcall function)
            (when (or (modal-text-scrolled *modal-text*)
                      (/= offset (modal-text-offset *modal-text*)))
              (modal-scroll-now (modal-text-offset *modal-text*))
              (update-screen)))))))

(defun modal-view ()
  "Three values: the first row in view, how many rows there are, and how many are in view.

Rows count from the top of the scrollback. While a command runs, it's the view that there
will be when it's done."
  (if *modal-text*
      (values (modal-text-offset *modal-text*) (modal-text-total *modal-text*)
              (modal-text-visible *modal-text*))
      (vt:terminal-scrollbar (terminal-handle *terminal*))))

(defun modal-scroll-now (row)
  "Scroll the terminal at once so that ROW is at the top, or as near as it gets.

If that's at the bottom, the view follows new output again. MODAL-SCROLL-TO is the one for
commands."
  (multiple-value-bind (offset total visible)
      (vt:terminal-scrollbar (terminal-handle *terminal*))
    (declare (ignore offset))
    ;; Being at the bottom is special: only then does the view follow new output.
    (if (>= (+ row visible) total)
        (vt:scroll-to-bottom (terminal-handle *terminal*))
        (vt:scroll-to-row (terminal-handle *terminal*) (max 0 row)))
    (setf (terminal-stale *terminal*) t)))

(defun modal-scroll-to (row)
  "Have ROW at the top of the view, or as near as it gets.

Inside WITH-MODAL-TEXT, the view only moves when the command is done."
  (multiple-value-bind (offset total visible) (modal-view)
    (let ((row (max 0 (min row (- total visible)))))
      (cond ((= row offset))
            (*modal-text* (setf (modal-text-offset *modal-text*) row))
            (t (modal-scroll-now row))))))

(defun modal-cursor ()
  "The place of the shell's cursor, or NIL if it's hidden or out of view.

It's (row column), with rows counted from the top of the scrollback, unlike TERMINAL-CURSOR."
  (cond (*modal-text* (modal-text-cursor *modal-text*))
        (t (update-screen)
           (when (terminal-cursor *terminal*)
             (destructuring-bind (column row) (terminal-cursor *terminal*)
               (list (+ row (modal-view)) column))))))

(defun modal-point ()
  "The place you're at in the current terminal, as (row column).

Until you go somewhere, that's where the shell's cursor is. If that can't be seen, it's the
start of the last row in view."
  (or (modal-place (modal-state))
      (modal-cursor)
      (multiple-value-bind (offset total visible) (modal-view)
        (list (min (1- total) (+ offset visible -1)) 0))))

(defun modal-read-rows (row)
  "Copy ROW and those around it into *MODAL-TEXT*.

It scrolls there and reads a screenful, since the next row to be read is most likely in it
too. MODAL-ROW calls this when it needs to."
  (destructuring-bind (total visible) (list (modal-text-total *modal-text*)
                                            (modal-text-visible *modal-text*))
    ;; A screenful at a time, always divided the same way, whichever way we're going.
    (let ((first (max 0 (min (* visible (floor row visible)) (- total visible)))))
      (modal-scroll-now first)
      (setf (modal-text-scrolled *modal-text*) t)
      (update-screen)
      (loop for cells across (terminal-screen *terminal*)
            for wrapped across (terminal-wrapped *terminal*)
            for y from first
            do (setf (gethash y (modal-text-rows *modal-text*))
                     (cons (map 'vector 'modal-cell-text cells) wrapped))))))

(defun modal-cell-text (cell)
  "What CELL says, as a string, or NIL for the second half of a wide character.

A blank cell is a space."
  (cond ((member (cell-width cell) '(:spacer-tail :spacer-head)) nil)
        ((string= "" (cell-text cell)) " ")
        (t (cell-text cell))))

(defun modal-row (row)
  "The text of each cell in ROW, as a vector. The second value is true if the row wraps.

That means that its text goes on in the next row. A cell is a string, or NIL for the second
half of a wide character. For a row that doesn't exist, the vector is empty. Only call it
inside WITH-MODAL-TEXT."
  (let ((rows (modal-text-rows *modal-text*)))
    (when (< -1 row (modal-text-total *modal-text*))
      (unless (gethash row rows) (modal-read-rows row)))
    (destructuring-bind (cells . wrapped) (gethash row rows '(#() . nil))
      (values cells wrapped))))

(defun modal-row-length (row)
  "How many cells of ROW there are up to the last one with something in it.

It's 0 for an empty row."
  (let ((last (position-if (lambda (text) (and text (string/= text " "))) (modal-row row)
                           :from-end t)))
    (if last (1+ last) 0)))

(defun modal-last-row ()
  "The last row that has text or the cursor. Below it, the screen is empty.

You can't go further down than this."
  (or (modal-text-last-row *modal-text*)
      (setf (modal-text-last-row *modal-text*)
            (max (or (first (modal-cursor)) 0)
                 (loop for row from (1- (modal-text-total *modal-text*)) downto 0
                       when (plusp (modal-row-length row)) return row
                       finally (return 0))))))

;;; A line is what a program printed as one, even if it takes several rows.

(defstruct modal-line
  "A line as a program printed it, even if it takes several rows of the window.

MODAL-LINE-AT makes one. Words, searches and yy work with these, so it makes no difference
how wide the window is."
  (text "")
  places first last)

(loop for (reader documentation)
        in '((modal-line-text "The text of the line, without spaces at the end.")
             (modal-line-places "The place of each character, (row column), as a vector.")
             (modal-line-first "The first row that the line is on.")
             (modal-line-last "The last row that the line is on."))
      do (setf (documentation reader 'function) documentation))

(defun modal-line-at (row)
  "The MODAL-LINE that ROW is part of, or NIL if there's no such row.

A row below MODAL-LAST-ROW doesn't count as one."
  (when (<= 0 row (modal-last-row))
    (let ((first row) (characters '()) (places '()))
      (loop while (and (plusp first) (nth-value 1 (modal-row (1- first))))
            do (decf first))
      (loop for y from first
            do (multiple-value-bind (cells wrapped) (modal-row y)
                 (loop for text across cells
                       for column from 0
                       do (loop for character across (or text "")
                                do (push character characters)
                                   (push (list y column) places)))
                 (unless (and wrapped (< y (modal-last-row)))
                   (let* ((text (coerce (nreverse characters) 'string))
                          (end (length (string-right-trim " " text))))
                     (return (make-modal-line
                              :text (subseq text 0 end)
                              :places (subseq (coerce (nreverse places) 'vector) 0 end)
                              :first first :last y)))))))))

(defun modal-line-length (line)
  "How many characters LINE has, without spaces at the end.

A wide character is one, though it takes two cells."
  (length (modal-line-text line)))

(defun modal-next-line (line)
  "The line after LINE, or NIL if it's the last.

MODAL-PREVIOUS-LINE goes the other way."
  (modal-line-at (1+ (modal-line-last line))))

(defun modal-previous-line (line)
  "The line before LINE, or NIL if it's the first one in the scrollback.

MODAL-NEXT-LINE goes the other way."
  (modal-line-at (1- (modal-line-first line))))

(defun modal-line-place (line index)
  "Where character number INDEX of LINE is, as (row column).

If there aren't that many, it's the last one, and in an empty line it's the start.
MODAL-LINE-INDEX goes the other way."
  (if (zerop (modal-line-length line))
      (list (modal-line-first line) 0)
      (aref (modal-line-places line) (max 0 (min index (1- (modal-line-length line)))))))

(defun modal-before-p (place other)
  "Whether PLACE comes before OTHER in the text. Both are (row column).

It's NIL if they're the same."
  (or (< (first place) (first other))
      (and (= (first place) (first other)) (< (second place) (second other)))))

(defun modal-line-index (line place)
  "The number of the character of LINE that's at PLACE.

It's LINE's length if PLACE is after its end. MODAL-LINE-PLACE goes the other way."
  (or (position-if-not (lambda (other) (modal-before-p other place)) (modal-line-places line))
      (modal-line-length line)))

(defun modal-here ()
  "Two values: the line you're on, and the number of the character you're at in it.

Most motions start with this. The number is the line's length if you're after its end."
  (let ((line (modal-line-at (min (first (modal-point)) (modal-last-row)))))
    (values line (modal-line-index line (modal-point)))))

(defun modal-scan (line index step function)
  "Look through the text from INDEX in LINE, until FUNCTION returns something, and return that.

FUNCTION gets each character and its place. It goes forward if STEP is 1, and back if it's
-1, on through other lines. If FUNCTION never returns anything, neither does this."
  (loop while line
        do (loop while (< -1 index (modal-line-length line))
                 do (let ((result (funcall function (char (modal-line-text line) index)
                                           (modal-line-place line index))))
                      (when result (return-from modal-scan result)))
                    (incf index step))
           (setf line (if (plusp step) (modal-next-line line) (modal-previous-line line))
                 index (if (and line (minusp step)) (1- (modal-line-length line)) 0))))

;;; ---------------------------------------------------------------------------
;;; Going places

(defun modal-clamp (place)
  "The nearest place to PLACE where you can be.

That's on text, or on the shell's cursor, and not on the second half of a wide character."
  (destructuring-bind (row column) place
    (let* ((row (max 0 (min row (modal-last-row))))
           (cursor (modal-cursor))
           (end (max (1- (modal-row-length row))
                     (if (eql row (first cursor)) (second cursor) 0)))
           (column (max 0 (min column end)))
           (cells (modal-row row)))
      (loop while (and (plusp column) (null (aref cells column))) ; half a character
            do (decf column))
      (list row column))))

(defun modal-go (place)
  "Be at PLACE from now on, and scroll if it's out of view. Returns where you are now.

It also changes the selection, if you're selecting. If you can't be at PLACE, it's the
nearest place. In a command, MODAL-MOVE is better, because it also knows about y."
  (let ((state (modal-state)) (place (modal-clamp place)))
    (setf (modal-place state) place)
    (modal-set-mark)
    (modal-follow-point)
    (modal-update-region)
    place))

;;; The mark. The binding leaves these functions out. GhosttyPoint, which they take by value,
;;; is laid out like the binding's SCROLL-VIEWPORT: a tag, and then the column and the row in
;;; the two halves of a word. Tag 2 is for rows that count from the top of the scrollback.

(cffi:defcfun ("ghostty_terminal_grid_ref_track" modal-track) :int
  "Have libghostty-vt keep a reference to the cell at POINT, and write it to REFERENCE.

The reference moves along with its text. Returns 0 if it worked. MODAL-SET-MARK calls this."
  (terminal :pointer) (point (:struct vt::scroll-viewport)) (reference :pointer))

(cffi:defcfun ("ghostty_tracked_grid_ref_point" modal-tracked-point) :int
  "Write where the cell of REFERENCE is now to POINT, counted in the way that TAG says.

Returns 0 if it worked, and something else if the cell is gone. MODAL-MARK-PLACE calls this."
  (reference :pointer) (tag :int) (point :pointer))

(cffi:defcfun ("ghostty_tracked_grid_ref_free" modal-free-reference) :void
  "Free REFERENCE, one that MODAL-TRACK made.

Every one has to be freed, also when its terminal closes: see MODAL-CLOSE."
  (reference :pointer))

(defun modal-set-mark ()
  "Put libghostty-vt's mark where the point is, or remove it if the point goes with the cursor.

Text moves to other rows when the window changes width, or when the scrollback is full. The
mark moves with it, and MODAL-MARK-PLACE says where to."
  (let ((state (modal-state)))
    (when (modal-mark state) (modal-free-reference (shiftf (modal-mark state) nil)))
    (when (modal-place state)
      (destructuring-bind (row column) (modal-place state)
        (cffi:with-foreign-object (reference :pointer)
          (when (zerop (modal-track (terminal-handle *terminal*)
                                    (list 'vt::tag 2 'vt::padding 0
                                          'vt::delta (logior column (ash row 32)) 'vt::rest 0)
                                    reference))
            (setf (modal-mark state) (cffi:mem-ref reference :pointer))))))))

(defun modal-mark-place ()
  "Where the mark of MODAL-SET-MARK is now, as (row column), or NIL.

It's NIL if there's no mark, or if its text is gone from the scrollback."
  (let ((mark (modal-mark (modal-state))))
    (when mark
      (cffi:with-foreign-object (point :uint32 2)
        (when (zerop (modal-tracked-point mark 2 point))
          (list (cffi:mem-aref point :uint32 1) (cffi:mem-aref point :uint16 0)))))))

(defun modal-follow-mark ()
  "Move the point and the selection along if their text went to other rows.

If the text is gone, the point goes to the top. MODAL-AFTER-OUTPUT calls this."
  (let* ((state (modal-state))
         (old (modal-place state))
         (new (when old (or (modal-mark-place) (list 0 0))))
         (rows (if old (- (first new) (first old)) 0)))
    (unless (zerop rows)
      (flet ((moved (place) (list (max 0 (+ (first place) rows)) (second place))))
        (setf (modal-place state) new
              (modal-region state) (mapcar #'moved (modal-region state)))
        (when (modal-anchor state)
          (setf (modal-anchor state) (moved (modal-anchor state))))))))

(defun modal-forget-place ()
  "Go with the shell's cursor again, wherever that goes.

It's what happens when you go back to typing, or send something to the shell."
  (setf (modal-place (modal-state)) nil
        (modal-goal (modal-state)) nil)
  (modal-set-mark))

(defun modal-follow-point ()
  "Scroll as little as needed to have the point in view.

If the point goes with the shell's cursor, it does nothing."
  (let ((place (modal-place (modal-state))))
    (when place
      (multiple-value-bind (offset total visible) (modal-view)
        (declare (ignore total))
        (cond ((< (first place) offset) (modal-scroll-to (first place)))
              ((>= (first place) (+ offset visible))
               (modal-scroll-to (- (first place) visible -1))))))))

(defun modal-follow-view ()
  "Move the point into the view if it's out, after the view was scrolled.

It stays in its column, in the nearest row that you can see. It's the opposite of
MODAL-FOLLOW-POINT."
  (with-modal-text
    (multiple-value-bind (offset total visible) (modal-view)
      (declare (ignore total))
      (destructuring-bind (row column) (modal-point)
        (modal-go (list (max offset (min row (+ offset visible -1))) column))))))

(defun modal-order (place other)
  "PLACE and OTHER as a list, with the one that comes first in the text first.

A region is such a list."
  (if (modal-before-p other place) (list other place) (list place other)))

(defun modal-whole-lines (region)
  "REGION, made bigger to have all of the lines it touches, or NIL if it's not on any.

Both are lists of a first and a last place. A line that wraps is taken whole."
  (let ((first (modal-line-at (first (first region))))
        (last (modal-line-at (min (first (second region)) (modal-last-row)))))
    (when (and first last)
      (list (list (modal-line-first first) 0)
            (list (modal-line-last last) (1- (terminal-columns *terminal*)))))))

(defun modal-update-region ()
  "Note what's selected now, for drawing and copying it.

That's from the MODAL-ANCHOR to the point, or the whole lines around that. MODAL-REGION has
it, and it's NIL if you're not selecting."
  (let ((state (modal-state)))
    (setf (modal-region state)
          (when (modal-visual-p)
            (let ((region (modal-order (modal-anchor state) (modal-point))))
              (if (eq :visual-line (modal-mode state))
                  (with-modal-text (modal-whole-lines region))
                  region))))))

(defvar *modal-motions* '()
  "Commands that can follow y, as a list of symbols.

DEFINE-MODAL-MOTION adds to it. After y, a key for any other command drops the y. Add a
command of your own here if it goes somewhere with MODAL-MOVE.")

(defun modal-move (kind function)
  "Go to the place that FUNCTION returns, or yank up to there after y.

FUNCTION takes no arguments, and can read any row, as in WITH-MODAL-TEXT. If it returns NIL,
nothing happens. KIND is about y: with :INCLUSIVE it takes the character there too, with
:EXCLUSIVE it doesn't, and with :LINE it takes whole lines. A :LINE motion also keeps to the
column you came from.

DEFINE-MODAL-MOTION is the usual way to use this."
  (with-modal-text
    (let ((state (modal-state))
          (from (modal-point))
          (place (funcall function)))
      (cond ((null place))
            (*modal-operator*
             (destructuring-bind (start end) (modal-order from place)
               (if (and (eq kind :exclusive) (equal start end))
                   (modal-forget)
                   (modal-yank-region (list start (if (eq kind :exclusive)
                                                      (list (first end) (1- (second end)))
                                                      end))
                                      (eq kind :line)))))
            (t (unless (eq kind :line) (setf (modal-goal state) nil))
               (modal-go place))))))

(defparameter *modal-motion-help* "
After y, this yanks from where you are to there. While you're selecting, it moves this end of
the selection. If there's nowhere to go, you stay where you are."
  "What the docstring of every motion ends with, since it's the same for all of them.
DEFINE-MODAL-MOTION adds it.")

(defmacro define-modal-motion (name kind label documentation &body body)
  "Define the command NAME, which goes to the place BODY returns, or stays if that's NIL.

A place is (row column), counted from the top of the scrollback. BODY can read any row, as in
WITH-MODAL-TEXT, and MODAL-COUNT is the number typed before the command. KIND says what y takes
when this motion follows it: :INCLUSIVE, :EXCLUSIVE or :LINE, as MODAL-MOVE has it.

LABEL is what which-key shows, as in DEFCOMMAND. DOCUMENTATION is what's special about this
motion, and *MODAL-MOTION-HELP* comes after it."
  `(progn
     (defcommand ,name ()
       (:label ,label)
       ,(format nil "~A~%~A" documentation *modal-motion-help*)
       (modal-move ,kind (lambda () ,@body)))
     (pushnew ',name *modal-motions*)
     ',name))

(defun modal-row-away (rows)
  "The place ROWS below the point, in the column you've kept to. Negative is above.

It notes that column the first time, so that a short row on the way doesn't change it."
  (let ((state (modal-state)))
    (destructuring-bind (row column) (modal-point)
      (unless (modal-goal state) (setf (modal-goal state) column))
      (modal-in-row (+ row rows)))))

(defun modal-in-row (row)
  "The place in ROW in the column that you've kept to, or else the one you're in.

After $, that's the end of the row. The place can be after the row's end, since MODAL-GO
finds the nearest one."
  (let ((goal (or (modal-goal (modal-state)) (second (modal-point)))))
    (list row (if (eq goal :end) (terminal-columns *terminal*) goal))))

(define-modal-motion modal-down :line "Down"
    "Go down a row, or as many as the number before it says.

You stay in the column you came from, also after rows that are shorter."
  (modal-row-away (modal-count)))

(define-modal-motion modal-up :line "Up"
    "Go up a row, or as many as the number before it says.

You stay in the column you came from, also after rows that are shorter."
  (modal-row-away (- (modal-count))))

(define-modal-motion modal-left :exclusive "Left"
    "Go left by a character, or as many as the number before it says.

It stops at the edge of the window, and doesn't go on in the row above."
  (destructuring-bind (row column) (modal-point)
    (list row (max 0 (- column (modal-count))))))

(define-modal-motion modal-right :exclusive "Right"
    "Go right by a character, or as many as the number before it says.

It stops at the edge of the window, and doesn't go on in the row below. A wide character counts
as one."
  (destructuring-bind (row column) (modal-point)
    (let ((cells (modal-row row)))
      (loop repeat (modal-count)
            do (incf column)
               (loop while (and (< column (length cells)) (null (aref cells column)))
                     do (incf column)))
      (list row (if *modal-operator* (min column (modal-row-length row)) column)))))

(define-modal-motion modal-line-beginning :exclusive "Line start"
    "Go to the start of the line.

A line that wraps in a narrow window counts as one, so this can be some rows up."
  (modal-line-place (modal-here) 0))

(define-modal-motion modal-line-text-start :exclusive "First character"
    "Go to the first character of the line that isn't a space.

A line that wraps in a narrow window counts as one, so this can be some rows up."
  (let ((line (modal-here)))
    (modal-line-place line (or (position #\Space (modal-line-text line) :test #'char/=) 0))))

(define-modal-motion modal-line-end-inclusive :inclusive "Line end"
    "Go to the end of the line.

A number goes further down: with 2 it's the end of the next line. MODAL-LINE-END, which $ runs,
also stays at line ends when you go up and down."
  (let ((line (modal-here)))
    (loop repeat (1- (modal-count))
          do (setf line (or (modal-next-line line) line)))
    (modal-line-place line (modal-line-length line))))

(defcommand modal-line-end ()
  (:label "Line end")
  "Go to the end of the line, and stay at line ends with j and k.

A number goes further down: 2$ is the end of the next line. After y, it yanks up to there. A
line that wraps in a narrow window counts as one.

It uses MODAL-LINE-END-INCLUSIVE, and then sets MODAL-GOAL to :END, which is what keeps you at
line ends."
  (modal-line-end-inclusive)
  (setf (modal-goal (modal-state)) :end))

(pushnew 'modal-line-end *modal-motions*)

(define-modal-motion modal-first-line :line "First line"
    "Go to the top of the scrollback, or to a row by number.

With 12 before it, it goes to row 12, counted from the oldest one that's kept."
  (modal-in-row (1- (modal-count))))

(define-modal-motion modal-last-line :line "Last line"
    "Go to the last row, or to a row by number.

With 12 before it, it goes to row 12, counted from the oldest one that's kept."
  (modal-in-row (if *modal-count* (1- *modal-count*) (modal-last-row))))

(define-modal-motion modal-view-top :line "Top of the view"
    "Go to the top row in view.

With a number, it's that many rows from the top: 3 goes to the third one."
  (modal-in-row (+ (modal-view) (modal-count) -1)))

(define-modal-motion modal-view-middle :line "Middle of the view"
    "Go to the middle row in view.

Empty rows below the last text don't count."
  (multiple-value-bind (offset total visible) (modal-view)
    (declare (ignore total))
    (modal-in-row (floor (+ offset (min (+ offset visible -1) (modal-last-row))) 2))))

(define-modal-motion modal-view-bottom :line "Bottom of the view"
    "Go to the bottom row in view that has text.

With a number, it's that many rows from the bottom: 3 goes to the third one from there."
  (multiple-value-bind (offset total visible) (modal-view)
    (declare (ignore total))
    (modal-in-row (max offset (- (min (+ offset visible -1) (modal-last-row))
                                 (1- (modal-count)))))))

(defun modal-screens-away (screens)
  "The place SCREENS below, in windowfuls, after scrolling by as much. Negative is above.

SCREENS can be a fraction. MODAL-COUNT multiplies it."
  (multiple-value-bind (offset total visible) (modal-view)
    (declare (ignore total))
    (let ((rows (truncate (* screens visible (modal-count)))))
      (modal-scroll-to (+ offset rows))
      (modal-row-away rows))))

(define-modal-motion modal-half-screen-down :line "Down half a screen"
    "Go down half a screen, and scroll by as much.

A number says how many times."
  (modal-screens-away 1/2))

(define-modal-motion modal-half-screen-up :line "Up half a screen"
    "Go up half a screen, and scroll by as much.

A number says how many times."
  (modal-screens-away -1/2))

(define-modal-motion modal-screen-down :line "Down a screen"
    "Go down a screen, and scroll by as much.

A number says how many screens."
  (modal-screens-away 1))

(define-modal-motion modal-screen-up :line "Up a screen"
    "Go up a screen, and scroll by as much.

A number says how many screens."
  (modal-screens-away -1))

(defcommand modal-scroll-line-down ()
  (:label "Scroll down a line")
  "Scroll down a row, or as many as the number before it says.

You stay on your text until it goes out of view, and then in the first row that's left.
SCROLL-VIEW does the scrolling."
  (scroll-view (modal-count)))

(defcommand modal-scroll-line-up ()
  (:label "Scroll up a line")
  "Scroll up a row, or as many as the number before it says.

You stay on your text until it goes out of view, and then in the last row that's left.
SCROLL-VIEW does the scrolling."
  (scroll-view (- (modal-count))))

(defun modal-scroll-point-to (rows)
  "Scroll so that the row you're on is ROWS below the top of the view.

You stay where you are in the text. At the ends of the scrollback it goes as far as it can."
  (with-modal-text
    (modal-go (modal-point))
    (modal-scroll-to (- (first (modal-point)) rows))
    (modal-follow-point)))

(defcommand modal-point-to-top ()
  (:label "This line to the top")
  "Scroll so that the row you're on is at the top.

You stay where you are in the text. It goes as far as it can: near the end of the scrollback
there isn't enough text below. MODAL-SCROLL-POINT-TO puts the row anywhere in the view."
  (modal-scroll-point-to 0))

(defcommand modal-point-to-middle ()
  (:label "This line to the middle")
  "Scroll so that the row you're on is in the middle.

You stay where you are in the text. It goes as far as it can, at either end of the scrollback.
MODAL-SCROLL-POINT-TO puts the row anywhere in the view."
  (modal-scroll-point-to (floor (terminal-lines *terminal*) 2)))

(defcommand modal-point-to-bottom ()
  (:label "This line to the bottom")
  "Scroll so that the row you're on is at the bottom.

You stay where you are in the text. It goes as far as it can: near the top of the scrollback
there isn't enough text above. MODAL-SCROLL-POINT-TO puts the row anywhere in the view."
  (modal-scroll-point-to (1- (terminal-lines *terminal*))))

;;; Words. A word is letters, or else punctuation. A big one is anything between spaces.

(defun modal-kind (character big)
  "What CHARACTER is, for finding words: :SPACE, :WORD or :PUNCTUATION.

*MODAL-WORD-CHARACTERS* says what's in a word besides letters and digits. If BIG is true,
everything except a space is :WORD."
  (cond ((char= character #\Space) :space)
        ((or big (alphanumericp character) (find character *modal-word-characters*)) :word)
        (t :punctuation)))

(defun modal-run-end (text index big &optional (step 1))
  "The first index in TEXT, from INDEX on, where another kind of character is.

STEP is 1 to go right and -1 to go left. It can be one past either end of TEXT, so -1 too.
BIG is as for MODAL-KIND."
  (loop with kind = (modal-kind (char text index) big)
        while (and (< -1 index (length text)) (eq kind (modal-kind (char text index) big)))
        do (incf index step)
        finally (return index)))

(defun modal-word-forward-from (line index big)
  "Where the next word starts after INDEX in LINE, as two values: the line and the index.

An empty line counts as a word. If there's none, it's the end of the last line. BIG is true
for words between spaces."
  (let ((text (modal-line-text line)))
    (when (and (< index (length text)) (char/= #\Space (char text index)))
      (setf index (modal-run-end text index big)))
    (loop
      (let ((start (position #\Space text :start (min index (length text)) :test #'char/=)))
        (when start (return (values line start))))
      (let ((next (modal-next-line line)))
        (unless next (return (values line (length text))))
        (setf line next text (modal-line-text line) index 0)
        (when (string= text "") (return (values line 0)))))))

(defun modal-word-end-from (line index big)
  "Where this word ends, or the next one if it ends at INDEX in LINE.

It's two values, the line and the index. If there's no more, it's the end of the last line.
BIG is true for words between spaces."
  (loop
    (let* ((text (modal-line-text line))
           (start (position #\Space text :start (min (1+ index) (length text))
                                         :test #'char/=)))
      (when start (return (values line (1- (modal-run-end text start big)))))
      (let ((next (modal-next-line line)))
        (unless next (return (values line (length text))))
        (setf line next index -1)))))

(defun modal-word-back-from (line index big &optional end)
  "Where this word starts, or the one before if it starts at INDEX in LINE.

It's two values, the line and the index. With END, it's where the word before this one ends.
If there's none, it's the start of the first line. BIG is true for words between spaces."
  (let ((text (modal-line-text line)))
    (when (and end (< index (length text)) (char/= #\Space (char text index)))
      (setf index (1+ (modal-run-end text index big -1))))
    (loop
      (let ((last (position #\Space text :end (min index (length text)) :from-end t
                                         :test #'char/=)))
        (when last
          (return (values line (if end last (1+ (modal-run-end text last big -1)))))))
      (let ((previous (modal-previous-line line)))
        (unless previous (return (values line 0)))
        (setf line previous text (modal-line-text line) index (length text))
        (when (string= text "") (return (values line 0)))))))

(defun modal-repeat-word (function &rest arguments)
  "The place where FUNCTION gets to, after as many times as MODAL-COUNT says.

FUNCTION is one that takes a line, an index and then ARGUMENTS, and returns the next line
and index, such as MODAL-WORD-FORWARD-FROM."
  (multiple-value-bind (line index) (modal-here)
    (loop repeat (modal-count)
          do (setf (values line index) (apply function line index arguments)))
    (modal-line-place line index)))

(defun modal-next-word (big)
  "The place where w goes, or W if BIG is true.

After y, it stays in the line, so that yw takes no more than the last word there."
  (if *modal-operator*
      (multiple-value-bind (line index) (modal-here)
        (let ((from line))
          (loop repeat (modal-count)
                do (setf (values line index) (modal-word-forward-from line index big)))
          (when (/= (modal-line-first line) (modal-line-first from))
            (setf line from index (modal-line-length from))))
        ;; One past the end is also a place, because y doesn't take the last one.
        (if (< index (modal-line-length line))
            (modal-line-place line index)
            (destructuring-bind (row column) (modal-line-place line index)
              (list row (1+ column)))))
      (modal-repeat-word 'modal-word-forward-from big)))

(define-modal-motion modal-word :exclusive "Next word"
    "Go to the start of the next word.

A word is letters and digits, and what's in *MODAL-WORD-CHARACTERS*, or else punctuation. A
number says how many words. An empty line counts as one. After y, it stays in this line."
  (modal-next-word nil))

(define-modal-motion modal-big-word :exclusive "Next big word"
    "Go to the start of the next word between spaces.

Punctuation is part of such a word, so a file name or an address is one. A number says how many
words. After y, it stays in this line."
  (modal-next-word t))

(define-modal-motion modal-word-end :inclusive "Word end"
    "Go to the end of this word, or of the next one if you're there already.

A word is letters and digits, and what's in *MODAL-WORD-CHARACTERS*, or else punctuation. A
number says how many words."
  (modal-repeat-word 'modal-word-end-from nil))

(define-modal-motion modal-big-word-end :inclusive "Big word end"
    "Go to the end of this word between spaces, or of the next one.

Punctuation is part of such a word, so a file name or an address is one. A number says how many
words."
  (modal-repeat-word 'modal-word-end-from t))

(define-modal-motion modal-word-back :exclusive "Previous word"
    "Go to the start of this word, or of the one before if you're there already.

A word is letters and digits, and what's in *MODAL-WORD-CHARACTERS*, or else punctuation. A
number says how many words."
  (modal-repeat-word 'modal-word-back-from nil))

(define-modal-motion modal-big-word-back :exclusive "Previous big word"
    "Go to the start of this word between spaces, or of the one before.

Punctuation is part of such a word, so a file name or an address is one. A number says how many
words."
  (modal-repeat-word 'modal-word-back-from t))

(define-modal-motion modal-word-end-back :inclusive "Previous word end"
    "Go back to the end of the word before this one.

A word is letters and digits, and what's in *MODAL-WORD-CHARACTERS*, or else punctuation. A
number says how many words."
  (modal-repeat-word 'modal-word-back-from nil t))

(define-modal-motion modal-big-word-end-back :inclusive "Previous big word end"
    "Go back to the end of the word between spaces before this one.

Punctuation is part of such a word, so a file name or an address is one. A number says how many
words."
  (modal-repeat-word 'modal-word-back-from t t))

;;; Paragraphs, which are lines between empty ones

(defun modal-paragraph (next)
  "The place of the empty line after this paragraph, or before it.

NEXT is the function that goes to another line: MODAL-NEXT-LINE or MODAL-PREVIOUS-LINE.
MODAL-COUNT says how many paragraphs. Without an empty line, it's the end of the text or its
start."
  (let ((line (modal-here)))
    (loop repeat (modal-count)
          do (loop with text-seen = nil
                   for other = (funcall next line)
                   while other
                   do (setf line other)
                      (if (string= "" (modal-line-text line))
                          (when text-seen (return))
                          (setf text-seen t))))
    (if (and (eq next 'modal-next-line) (null (modal-next-line line)))
        (modal-line-place line (modal-line-length line))
        (modal-line-place line 0))))

(define-modal-motion modal-paragraph-forward :exclusive "Next paragraph"
    "Go to the empty line after this paragraph.

Without one, it goes to the end of the text. A number says how many paragraphs."
  (modal-paragraph 'modal-next-line))

(define-modal-motion modal-paragraph-back :exclusive "Previous paragraph"
    "Go to the empty line before this paragraph.

Without one, it goes to the start of the scrollback. A number says how many paragraphs."
  (modal-paragraph 'modal-previous-line))

;;; Finding a character in the line

(defvar *modal-last-find* nil
  "What the last f, F, t or T looked for, as (character step before), or NIL.

MODAL-FIND takes these. The commands on ; and , repeat it.")

(defun modal-find (character step before &optional again)
  "Go to the next CHARACTER in this line, or the previous one if STEP is -1.

BEFORE stops next to it, as t does. AGAIN is true for a repeat, which then doesn't find the
character you're already next to. If there aren't as many as MODAL-COUNT says, you stay."
  (modal-move (if (plusp step) :inclusive :exclusive)
              (lambda ()
                (multiple-value-bind (line index) (modal-here)
                  (when (and again before) (incf index step))
                  (loop repeat (modal-count)
                        do (loop do (incf index step)
                                 while (and (< -1 index (modal-line-length line))
                                            (char/= character
                                                    (char (modal-line-text line) index)))))
                  (when (< -1 index (modal-line-length line))
                    (modal-line-place line (if before (- index step) index)))))))

(defmacro define-modal-find (name label documentation step before)
  "Define the command NAME, which goes to the next character that's typed, in this line.

STEP is 1 to look to the right, and -1 to the left. With BEFORE it stops next to the character.
LABEL and DOCUMENTATION are as in DEFINE-MODAL-MOTION."
  `(progn
     (defcommand ,name ()
       (:label ,label)
       ,(format nil "~A~%~A" documentation *modal-motion-help*)
       (modal-read-character (lambda (character)
                               (setf *modal-last-find* (list character ,step ,before))
                               (modal-find character ,step ,before))))
     (pushnew ',name *modal-motions*)))

(define-modal-find modal-find-character "Find character"
    "Go to the next character you type, in this line.

fx goes right to the next x. With a number it's that many further, and ; repeats it."
  1 nil)

(define-modal-find modal-find-character-back "Find character back"
    "Go back to the character you type, in this line.

Fx goes left to the previous x. With a number it's that many further, and ; repeats it."
  -1 nil)

(define-modal-find modal-until-character "Until character"
    "Go right up to the next character you type, in this line.

tx stops just before the next x. With a number it's that many further, and ; repeats it."
  1 t)

(define-modal-find modal-until-character-back "Until character back"
    "Go back until the character you type, in this line.

Tx goes left and stops just after the previous x. With a number it's that many further, and ;
repeats it."
  -1 t)

(defun modal-repeat-find (direction)
  "Repeat *MODAL-LAST-FIND* in the same DIRECTION, 1, or the other way, -1.

If there's nothing to repeat, it says so."
  (if *modal-last-find*
      (destructuring-bind (character step before) *modal-last-find*
        (modal-find character (* direction step) before t))
      (message "There's no f or t to repeat")))

(defcommand modal-find-again ()
  (:label "Find again")
  "Repeat the last f, F, t or T.

It looks for the same character in the same direction, in this line. A number says how many
times. After t or T, it doesn't find the character you're already next to. *MODAL-LAST-FIND*
has what it repeats, and it's the same in every buffer."
  (modal-repeat-find 1))

(defcommand modal-find-again-back ()
  (:label "Find again, backward")
  "Repeat the last f, F, t or T the other way.

It looks for the same character in this line, but to the left after f or t, and to the right
after F or T. A number says how many times. The direction isn't kept: the next ; goes the way
it did before."
  (modal-repeat-find -1))

(pushnew 'modal-find-again *modal-motions*)
(pushnew 'modal-find-again-back *modal-motions*)

;;; Brackets

(defparameter *modal-brackets* '((#\( . #\)) (#\[ . #\]) (#\{ . #\}) (#\< . #\>))
  "The pairs of brackets, as a list of (open . close).

MODAL-MATCHING-BRACKET goes by it, but leaves out < and >, since those are more often
something else.")

(defun modal-bracket (line index step open close)
  "The place of the bracket that ends what INDEX in LINE is inside of, or NIL.

Going forward, with STEP 1, that's the CLOSE that belongs to it, and an OPEN on the way
starts another pair inside. With -1 it looks for the OPEN. It looks through other lines too."
  (when (minusp step) (rotatef open close))
  (let ((depth 0))
    (modal-scan line index step
                (lambda (character place)
                  (cond ((char= character open) (incf depth) nil)
                        ((char/= character close) nil)
                        ((zerop depth) place)
                        (t (decf depth) nil))))))

(define-modal-motion modal-matching-bracket :inclusive "Matching bracket"
    "Go to the bracket that belongs to this one: ( and ), [ and ], or { and }.

If you're not on a bracket, it takes the next one in this line. The other one can be on another
line."
  (multiple-value-bind (line index) (modal-here)
    (let* ((text (modal-line-text line))
           (start (position-if (lambda (character) (find character "()[]{}")) text
                               :start (min index (length text))))
           (bracket (and start (char text start)))
           (opens (assoc bracket *modal-brackets*))
           (closes (rassoc bracket *modal-brackets*)))
      (cond (opens (modal-bracket line (1+ start) 1 (car opens) (cdr opens)))
            (closes
             (if (zerop start)
                 (let ((previous (modal-previous-line line)))
                   (when previous
                     (modal-bracket previous (1- (modal-line-length previous)) -1
                                    (car closes) (cdr closes))))
                 (modal-bracket line (1- start) -1 (car closes) (cdr closes))))))))

;;; ---------------------------------------------------------------------------
;;; Searching

(defvar *modal-searches* '()
  "What you've searched for, the newest first, as a list of strings.

The up arrow in a search goes through it.")

(defvar *modal-search* nil
  "The last search, as (text step), or NIL. STEP is 1 for down and -1 for up.

n and N repeat it, and so does an empty search. It's the same in every buffer.")

(defun modal-search-in (text line start step)
  "Where TEXT is in LINE, as an index, or NIL.

With STEP 1 it's the first one from START on, and with -1 the last one that starts before
START. Small letters also find capitals, unless there's a capital in TEXT."
  (let ((test (if (some #'upper-case-p text) #'char= #'char-equal))
        (line (modal-line-text line)))
    (if (plusp step)
        (and (<= start (length line)) (search text line :start2 start :test test))
        (search text line :from-end t :test test
                          :end2 (max 0 (min (length line) (+ start (length text) -1)))))))

(defun modal-search-from (text step)
  "The place of the next TEXT after the point, or the one before if STEP is -1, or NIL.

It goes on from the other end if it has to, and says so."
  (multiple-value-bind (line index) (modal-here)
    (let ((first-row (modal-line-first line)))
      (loop with start = (if (plusp step) (1+ index) index)
            with around = nil
            do (let ((found (modal-search-in text line start step)))
                 (when found
                   (when around (message "Went on from the ~:[bottom~;top~]" (plusp step)))
                   (return (modal-line-place line found))))
               (when (and around (= first-row (modal-line-first line)))
                 (return nil))
               (setf line (if (plusp step) (modal-next-line line) (modal-previous-line line)))
               (unless line
                 (setf around t
                       line (modal-line-at (if (plusp step) 0 (modal-last-row)))))
               (setf start (if (plusp step) 0 (modal-line-length line)))))))

(defun modal-search-again-by (direction)
  "Go to the next match of *MODAL-SEARCH*, or the previous one if DIRECTION is -1.

That's seen from the direction of the search. MODAL-COUNT says how many matches. If there's
none, or nothing was searched for, it says so."
  (if *modal-search*
      (destructuring-bind (text step) *modal-search*
        (modal-move :exclusive
                    (lambda ()
                      (let ((from (modal-point)) (place nil))
                        (loop repeat (modal-count)
                              do (setf place (modal-search-from text (* direction step)))
                              while place
                              ;; The next one counts from there.
                              do (setf (modal-place (modal-state)) place))
                        (setf (modal-place (modal-state)) from)
                        (unless place (message "~A isn't here" text))
                        place))))
      (message "There's no search to repeat")))

(defun modal-ask-search (prompt step)
  "Ask for a text to search for with PROMPT, and go to it.

STEP is 1 to search down, and -1 to search up. An empty answer searches for the last text
again, in that text's own direction."
  (let ((terminal *terminal*))
    (ask prompt (lambda (text)
                  (when (string/= text "") (setf *modal-search* (list text step)))
                  (when (eq terminal *terminal*) (modal-search-again-by 1)))
         :history '*modal-searches*)))

(defcommand modal-search-forward ()
  (:label "Search down")
  "Search for text from here on down, also in the scrollback.

Small letters also find capitals. A capital in what you type makes the difference matter. It's
plain text, not a pattern. After the last row it goes on from the top, and says so.

An empty answer searches for the last text again. n and N go to other matches. The up arrow
brings back earlier searches, from *MODAL-SEARCHES*."
  (modal-ask-search "/" 1))

(defcommand modal-search-back ()
  (:label "Search up")
  "Search for text from here on up, also in the scrollback.

Small letters also find capitals. A capital in what you type makes the difference matter. It's
plain text, not a pattern. After the first row it goes on from the bottom, and says so.

An empty answer searches for the last text again. n goes further up, and N back down. The up
arrow brings back earlier searches, from *MODAL-SEARCHES*."
  (modal-ask-search "?" -1))

(defcommand modal-search-next ()
  (:label "Next match")
  "Go to the next match of the last search.

It goes in the direction of that search: down after /, up after ?. A number says how many
matches. After y, it yanks up to the match. *MODAL-SEARCH* has the text and the direction,
which are the same in every buffer."
  (modal-search-again-by 1))

(defcommand modal-search-previous ()
  (:label "Previous match")
  "Go to the previous match of the last search.

It goes against the direction of that search: up after /, down after ?. A number says how many
matches. After y, it yanks from the match to here."
  (modal-search-again-by -1))

(pushnew 'modal-search-next *modal-motions*)
(pushnew 'modal-search-previous *modal-motions*)

(defun modal-search-word (step)
  "Search for the word you're on: down if STEP is 1, and up if it's -1.

It becomes the *MODAL-SEARCH*, so n and N go on from there. If you're between words, it says
so."
  (let ((word (with-modal-text
                (let ((region (modal-word-region nil nil)))
                  (when region (modal-region-text region nil))))))
    (cond ((or (null word) (string= "" (string-trim " " word)))
           (message "There's no word here"))
          (t (setf *modal-search* (list word step))
             (modal-search-again-by 1)))))

(defcommand modal-search-word-forward ()
  (:label "Search word down")
  "Search down for the word you're on.

It finds that text inside longer words too, unlike vim. *MODAL-WORD-CHARACTERS* says what's
part of a word. n and N go on from there."
  (modal-search-word 1))

(defcommand modal-search-word-back ()
  (:label "Search word up")
  "Search up for the word you're on.

It finds that text inside longer words too, unlike vim. *MODAL-WORD-CHARACTERS* says what's
part of a word. n goes further up, and N back down."
  (modal-search-word -1))

;;; ---------------------------------------------------------------------------
;;; Text objects, such as iw: they follow y, or v

(defun modal-select-object (region line)
  "Select REGION, or yank it after y.

REGION is a list of its first and last place, or NIL to say that there's none here. LINE is
true to take whole lines. DEFINE-MODAL-OBJECT uses this."
  (cond ((null region) (message "There's none here"))
        (*modal-operator* (modal-yank-region region line))
        (t (let ((state (modal-state)))
             (setf (modal-mode state) (if line :visual-line :visual)
                   (modal-anchor state) (first region)
                   (modal-goal state) nil)
             (modal-go (second region))))))

(defparameter *modal-object-help* "
After y, this is what's yanked, and while you're selecting, it becomes the selection. If
there's none here, the bottom bar says so."
  "What the docstring of every text object ends with. DEFINE-MODAL-OBJECT adds it.")

(defmacro define-modal-object (name label documentation line &body body)
  "Define the command NAME, which selects what BODY returns: its first and last place, or NIL
if there's none here. After y, it yanks that instead.

LINE is true to take whole lines. LABEL is what which-key shows, as in DEFCOMMAND.
DOCUMENTATION is what's special about it, and *MODAL-OBJECT-HELP* comes after it."
  `(defcommand ,name ()
     (:label ,label)
     ,(format nil "~A~%~A" documentation *modal-object-help*)
     (with-modal-text (modal-select-object (progn ,@body) ,line))))

(defun modal-word-region (around big)
  "The word that you're on, or the space, as a list of its first and last place.

It's NIL after the end of the line. AROUND also takes the space after it, or the space
before if there's none. BIG is true for words between spaces."
  (multiple-value-bind (line index) (modal-here)
    (let ((text (modal-line-text line)))
      (when (< index (length text))
        (let ((start (1+ (modal-run-end text index big -1)))
              (end (modal-run-end text index big)))
          (when around
            (cond ((and (< end (length text)) (or (char= #\Space (char text index))
                                                  (char= #\Space (char text end))))
                   (setf end (modal-run-end text end big)))
                  ((and (plusp start) (char= #\Space (char text (1- start))))
                   (setf start (1+ (modal-run-end text (1- start) big -1))))))
          (list (modal-line-place line start) (modal-line-place line (1- end))))))))

(define-modal-object modal-inner-word "Word"
    "The word you're on, or the space if you're between words.

A word is letters and digits, and what's in *MODAL-WORD-CHARACTERS*, or else punctuation."
  nil (modal-word-region nil nil))

(define-modal-object modal-a-word "Word and space"
    "The word you're on, and the space after it.

If there's no space after it, it takes the space before. A word is letters and digits, and
what's in *MODAL-WORD-CHARACTERS*, or else punctuation."
  nil
  (modal-word-region t nil))

(define-modal-object modal-inner-big-word "Big word"
    "Everything around you up to a space.

Punctuation is part of it, so it takes a whole file name or address."
  nil
  (modal-word-region nil t))

(define-modal-object modal-a-big-word "Big word and space"
    "Everything around you up to a space, and the space after it.

If there's no space after it, it takes the space before. Punctuation is part of it, so it takes
a whole file name or address."
  nil
  (modal-word-region t t))

(define-modal-object modal-inner-paragraph "Paragraph"
    "The lines around you, up to an empty one on both sides.

On an empty line, it's the empty lines around that. It takes whole lines."
  t
  (let ((first (modal-here)) (last (modal-here)))
    (flet ((other (line next)
             (let ((other (funcall next line)))
               (and other (eq (string= "" (modal-line-text first))
                              (string= "" (modal-line-text other)))
                    other))))
      (loop for line = (other first 'modal-previous-line) while line do (setf first line))
      (loop for line = (other last 'modal-next-line) while line do (setf last line))
      (list (modal-line-place first 0) (modal-line-place last (modal-line-length last))))))

(defun modal-quoted-region (quote around)
  "What's between two of the character QUOTE in this line, as a list of two places, or NIL.

It's the pair around the point, or else the next one. AROUND takes the quotes too. Pairs are
counted from the start of the line. A quote with a backslash before it counts like any
other."
  (multiple-value-bind (line index) (modal-here)
    (let ((text (modal-line-text line)))
      (loop for start = (position quote text) then (position quote text :start (1+ end))
            for end = (and start (position quote text :start (1+ start)))
            while end
            when (<= index end)
              return (if around
                         (list (modal-line-place line start) (modal-line-place line end))
                         (when (> end (1+ start))
                           (list (modal-line-place line (1+ start))
                                 (modal-line-place line (1- end)))))))))

(defun modal-bracket-region (open close around)
  "What's between the brackets OPEN and CLOSE around the point, or NIL.

It's a list of the first and the last place. The brackets can be on different lines, and
it's the closest pair. AROUND takes the brackets too. Without that, it's NIL if there's
nothing between them."
  (multiple-value-bind (line index) (modal-here)
    (let* ((text (modal-line-text line))
           (character (and (< index (length text)) (char text index)))
           (start (if (eql character open)
                      (modal-line-place line index)
                      (modal-bracket line (if (eql character close)
                                              (1- index)
                                              (min index (1- (length text))))
                                     -1 open close)))
           (end (if (eql character close)
                    (modal-line-place line index)
                    (modal-bracket line (if (eql character open) (1+ index) index)
                                   1 open close))))
      (cond ((not (and start end)) nil)
            (around (list start end))
            (t (let ((first (modal-step start 1)) (last (modal-step end -1)))
                 (unless (modal-before-p last first) (list first last))))))))

(defun modal-step (place step)
  "The place of the character after PLACE, or before it if STEP is -1.

It goes on in the next line or the one before. At the end of all text, it's PLACE itself."
  (let* ((line (modal-line-at (first place)))
         (index (+ step (modal-line-index line place))))
    (if (minusp index)
        (let ((previous (modal-previous-line line)))
          (if previous (modal-line-place previous (modal-line-length previous)) place))
        (or (modal-scan line index step (lambda (character place)
                                          (declare (ignore character))
                                          place))
            place))))

(defmacro define-modal-pair (name what where region)
  "Define two text objects for a pair of characters: modal-inner-NAME, what's between them, and
modal-a-NAME, which has the pair too.

WHAT is the pair in words, for their labels and docs. WHERE is a variable whose value says
where they look, in a sentence or two. REGION is code that returns the first and
last place, and uses the variable AROUND, which is true for the second."
  (flet ((command (control) (intern (format nil control name) :seance))
         (docs (control) (format nil control what (symbol-value where))))
    `(progn
       (define-modal-object ,(command "MODAL-INNER-~A") ,(docs "Inside ~A")
           ,(docs "What's in the ~A around you, without the ~:*~A.~2%~A") nil
         (let ((around nil)) ,region))
       (define-modal-object ,(command "MODAL-A-~A") ,(docs "Around ~A")
           ,(docs "What's in the ~A around you, and the ~:*~A too.~2%~A") nil
         (let ((around t)) ,region)))))

(defparameter *modal-quote-help*
  "They have to be in one line. If you're not in a pair, it takes the next one in the line."
  "What the docstrings of text objects in quotes say about where they look.")

(defparameter *modal-bracket-help*
  "They can be on different lines. If there are several, one inside the other, it takes the
closest pair. If you're on a bracket, it takes that one's."
  "What the docstrings of text objects in brackets say about where they look.")

(define-modal-pair double-quotes "double quotes" *modal-quote-help*
  (modal-quoted-region #\" around))

(define-modal-pair single-quotes "single quotes" *modal-quote-help*
  (modal-quoted-region #\' around))

(define-modal-pair backquotes "backquotes" *modal-quote-help*
  (modal-quoted-region #\` around))

(define-modal-pair parentheses "parentheses" *modal-bracket-help*
  (modal-bracket-region #\( #\) around))

(define-modal-pair brackets "square brackets" *modal-bracket-help*
  (modal-bracket-region #\[ #\] around))

(define-modal-pair braces "braces" *modal-bracket-help*
  (modal-bracket-region #\{ #\} around))

(define-modal-pair angles "angle brackets" *modal-bracket-help*
  (modal-bracket-region #\< #\> around))

;;; ---------------------------------------------------------------------------
;;; Registers: a to z, 0 for the last thing yanked without a name, + and * for the
;;; clipboard. A capital adds to what's in the register.

(defvar *modal-registers* (make-hash-table)
  "What's in each register, as a table from its name, a character, to its text.

\" has the last yank into any register, and 0 the last one without a name. The clipboard
isn't here. The table is empty when Seance starts.")

(defun modal-register-text (name)
  "The text in the register NAME, a character, or \"\" if it's empty.

A capital is the same as its small letter. + and * are the clipboard. NIL is the one that p
uses if you don't name any: the clipboard, or the last yank if *MODAL-CLIPBOARD* is NIL."
  (cond ((or (member name '(#\+ #\*)) (and (null name) *modal-clipboard*)) (clipboard-text))
        ((null name) (gethash #\" *modal-registers* ""))
        (t (gethash (char-downcase name) *modal-registers* ""))))

(defun modal-set-register (name text)
  "Put TEXT in the register NAME, a character.

With a capital it's added to what's there. + and * are the clipboard. With NIL it goes to 0,
and to the clipboard too if *MODAL-CLIPBOARD* is true. Either way, \" also gets it."
  (when (and name (upper-case-p name))
    (setf name (char-downcase name)
          text (modal-joined (gethash name *modal-registers* "") text)))
  (cond ((member name '(#\+ #\*)) (setf (clipboard-text) text))
        (name (setf (gethash name *modal-registers*) text))
        (t (setf (gethash #\0 *modal-registers*) text)
           (when *modal-clipboard* (setf (clipboard-text) text))))
  (setf (gethash #\" *modal-registers*) text))

(defun modal-joined (old new)
  "OLD and NEW together, as one string.

If NEW is whole lines, it starts on a line of its own."
  (flet ((lines-p (text) (and (string/= text "")
                              (char= #\Newline (char text (1- (length text)))))))
    (if (and (lines-p new) (string/= old "") (not (lines-p old)))
        (format nil "~A~%~A" old new)
        (concatenate 'string old new))))

(defun modal-region-text (region line)
  "The text in REGION, a list of a first and a last place, as a string.

A line that wraps comes without a break. If LINE is true, it's all of the lines that REGION
touches, each with a newline after it."
  (destructuring-bind (start end) region
    (with-output-to-string (out)
      (loop for text-line = (modal-line-at (first start)) then (modal-next-line text-line)
            while (and text-line (<= (modal-line-first text-line) (first end)))
            for more = (> (first end) (modal-line-last text-line))
            do (let* ((text (modal-line-text text-line))
                      (places (modal-line-places text-line))
                      (from (if line 0 (modal-line-index text-line start)))
                      (to (if (or line more)
                              (length text)
                              (or (position-if (lambda (place) (modal-before-p end place))
                                               places)
                                  (length text)))))
                 (write-string text out :start from :end (max from to))
                 (when (or line more) (terpri out)))))))

(defun modal-yank-region (region line)
  "Put the text in REGION in the register that was named, and go to the start of it.

LINE is true to take whole lines. Then you stay in your column. It ends the selection, and
the bottom bar says how much was yanked."
  (let* ((name *modal-register*)
         (text (with-modal-text (modal-region-text region line)))
         (lines (count #\Newline text)))
    (modal-set-register name text)
    (modal-forget)
    (setf (modal-mode (modal-state)) :normal
          (modal-anchor (modal-state)) nil)
    (with-modal-text
      ;; Yanking lines stays in the column, like vim's yy.
      (modal-go (if line
                    (list (min (first (first region)) (first (modal-point)))
                          (second (modal-point)))
                    (first region))))
    (message "Yanked ~:[~D character~:P~;~*~D line~:P~]~@[ into ~A~]"
             line (length text) lines name)))

(defcommand modal-register ()
  (:label "Choose register")
  "Use the register you name next, for the yank or paste after it.

A letter is a register of your own, and a capital adds to what's in it. 0 has the last thing
you yanked without a name, and + and * are the system's clipboard. \"ayy yanks this line into
a, and \"ap pastes it.

It sets *MODAL-REGISTER*, which counts for one command. MODAL-REGISTER-TEXT reads a register."
  (modal-read-character (lambda (character)
                          (cond ((or (alphanumericp character) (find character "+*\""))
                                 (setf *modal-register*
                                       (unless (char= character #\") character)
                                       *modal-unfinished* t))
                                (t (message "~A isn't a register" character))))))

(defcommand modal-yank ()
  (:label "Yank")
  "Yank the selection, or what the motion after this goes over.

With something selected, it yanks that. If not, it waits for a motion, such as w or $, or for a
text object, such as iw. A number before y or before the motion repeats it, and both multiply.
Afterward you're at the start of what you yanked.

The text goes to the register you named with \". Without a name it goes to 0, and also to the
clipboard unless *MODAL-CLIPBOARD* is NIL. MODAL-YANK-REGION does the work."
  (if (modal-visual-p)
      (modal-yank-region (modal-region (modal-state))
                         (eq :visual-line (modal-mode (modal-state))))
      (setf *modal-operator* t
            *modal-operator-count* (shiftf *modal-count* nil)
            *modal-unfinished* t)))

(defcommand modal-yank-lines ()
  (:label "Yank lines")
  "Yank whole lines: this one, or as many as the number before it says.

With something selected, it yanks every line that the selection touches. A line that wraps in a
narrow window counts as one. You stay in the column where you were."
  (with-modal-text
    (if (modal-visual-p)
        (modal-yank-region (modal-region (modal-state)) t)
        (let* ((line (modal-here)) (last line))
          (loop repeat (1- (modal-count))
                do (setf last (or (modal-next-line last) last)))
          (modal-yank-region (list (list (first (modal-point)) 0)
                                   (list (modal-line-last last) 0))
                             t)))))

(defcommand modal-paste ()
  (:label "Paste")
  "Paste a register into the shell, without running it.

Without a register named with \", it pastes the clipboard, or the last yank if
*MODAL-CLIPBOARD* is NIL. Newlines at the end stay out, and the shell is told that it's a
paste, so that nothing runs before you press Return. A number pastes it that many times.

It lands at the shell's cursor, which isn't always where you are. You stay in normal mode."
  (let ((text (string-right-trim '(#\Newline) (modal-register-text *modal-register*)))
        (count (modal-count)))
    (cond ((null (terminal-shell *terminal*))
           (message "This buffer has no shell to paste into"))
          ((string= text "") (message "There's nothing to paste"))
          (t (modal-leave-visual)
             (modal-wake-shell "a")
             (loop repeat count
                   do (send-bytes (vt:paste-encode
                                   (sb-ext:string-to-octets text :external-format :utf-8)
                                   :bracketed (terminal-mode-p 2004))))
             (scroll-view-to-bottom)))))

(defcommand modal-show-registers ()
  (:label "Show registers")
  "Show what's in the registers.

Each line has a register's name and its text, with spaces for newlines. \" is the last thing
you yanked, into any register. The clipboard isn't in the list. *MODAL-REGISTERS* has them,
from character to text, and they last until Seance quits."
  (show-help (format nil "Registers~2%~:{  ~A  ~A~%~}"
                     (sort (loop for name being the hash-keys of *modal-registers*
                                   using (hash-value text)
                                 collect (list name (substitute #\Space #\Newline text)))
                           #'char< :key #'first))))

;;; ---------------------------------------------------------------------------
;;; Going from mode to mode

(defun modal-leave-visual ()
  "Stop selecting, if you were, and go back to normal mode.

You stay where you are. In another mode, nothing changes."
  (let ((state (modal-state)))
    (setf (modal-anchor state) nil (modal-region state) nil)
    (when (modal-visual-p) (setf (modal-mode state) :normal))))

(defcommand modal-normal ()
  (:label "Normal mode")
  "Go to normal mode, where vim's keys move, select and yank.

This is what Escape does at the shell's prompt. By name, or after the leader key, it also works
while a program runs. If something is selected, it isn't anymore, and a command that you've
half typed is dropped.

Each buffer has a mode of its own, in the MODAL-STATE of its terminal. When a program such as
vim takes the whole screen, or gives it back, the buffer goes back to typing."
  (modal-leave-visual)
  (modal-forget)
  (when (modal-insert-p)
    (setf (modal-full-screen (modal-state)) (full-screen-program-p)
          (modal-shell-waits (modal-state)) nil))
  (setf (modal-mode (modal-state)) :normal)
  (clear-message))                      ; the bottom bar says the mode

(defun modal-start-typing ()
  "Go to insert mode, where you type as always.

The view goes to the bottom, and nothing is selected any more. It sends nothing to the
shell, so the commands i and a do more than this."
  (modal-leave-visual)
  (let ((state (modal-state)))
    (setf (modal-mode state) :insert))
  (modal-forget-place)
  (clear-message)
  (scroll-view-to-bottom))

;;; A shell with vi keys has a command mode of its own. If Escape took it there on the way to
;;; ours, then on the way back it needs one of its own keys, or it takes text for commands.

(defun modal-wake-shell (key)
  "Send KEY, such as \"i\", to the shell if we left it in its own vi command mode.

Escape can take a shell with vi keys there on the way to our normal mode. Without this, it
would take what you type next for commands. It does nothing otherwise."
  (when (shiftf (modal-shell-waits (modal-state)) nil)
    (send-bytes (sb-ext:string-to-octets key))))

(defun modal-shell-files ()
  "The files in which your shell is told which keys to use, as a list of the ones that exist.

It goes by the name of *SHELL*. For zsh and fish it knows their files, and for others those
of bash."
  (let ((shell (file-namestring (or *shell* ""))))
    (remove-if-not #'probe-file
                   (mapcar #'user-file
                           (cond ((search "zsh" shell) '(".zshenv" ".zprofile" ".zshrc"))
                                 ((search "fish" shell) '(".config/fish/config.fish"))
                                 (t '(".inputrc" ".bash_profile" ".bashrc" ".profile")))))))

(defun modal-guess-shell-keys ()
  "Which keys the shell's configuration asks for: :VI or :EMACS.

It looks for lines such as bindkey -v in MODAL-SHELL-FILES, and the last one counts. It
doesn't run anything, so it can be wrong if yours is set up in another file. Then set
*MODAL-SHELL-KEYS*."
  (let ((keys (if (and (search "zsh" (or *shell* ""))
                       ;; Without such a line, zsh goes by these.
                       (some (lambda (name) (search "vi" (or (sb-posix:getenv name) "")))
                             '("VISUAL" "EDITOR")))
                  :vi
                  :emacs)))
    (dolist (file (modal-shell-files) keys)
      (dolist (line (ignore-errors (uiop:read-file-lines file)))
        (let ((line (string-left-trim " " line)))
          (flet ((says (&rest texts) (some (lambda (text) (search text line)) texts)))
            (cond ((eql 0 (search "#" line)))
                  ((says "bindkey -v" "set -o vi" "editing-mode vi" "fish_vi_key_bindings"
                         "zsh-vi-mode")
                   (setf keys :vi))
                  ((says "bindkey -e" "set -o emacs" "editing-mode emacs"
                         "fish_default_key_bindings")
                   (setf keys :emacs)))))))))

(defvar *modal-guessed-keys* nil
  "What MODAL-GUESS-SHELL-KEYS said, or NIL if it hasn't been asked yet.

It's kept, so the files are only read once. Set it to NIL after changing them.")

(defun modal-shell-keys ()
  "The keys that your shell edits its line with: :VI or :EMACS.

It's *MODAL-SHELL-KEYS*, or the guess if that's :GUESS."
  (if (eq *modal-shell-keys* :guess)
      (or *modal-guessed-keys* (setf *modal-guessed-keys* (modal-guess-shell-keys)))
      *modal-shell-keys*))

(defun modal-line-editor-p ()
  "Whether arrow keys would move the cursor in what's being typed at a prompt.

It's NIL without a shell, or while a program has the whole screen."
  (and (terminal-shell *terminal*) (not (full-screen-program-p))))

(defun modal-steps-to-point (extra)
  "How many characters the shell's cursor has to move to get to the point.

Negative is to the left. EXTRA is added, so 1 is for getting to just after the point. It's 0
if the point isn't in the line that's being typed."
  (with-modal-text
    (let ((from (modal-cursor)) (to (modal-place (modal-state))))
      (if (and from to (= (modal-line-first (modal-line-at (first from)))
                          (modal-line-first (modal-line-at (first to)))))
          (destructuring-bind (start end) (modal-order from to)
            (let ((steps (loop for row from (first start) to (first end)
                               sum (count-if #'identity (modal-row row)
                                             :start (if (= row (first start)) (second start) 0)
                                             :end (when (= row (first end)) (second end))))))
              ;; At the cursor there's no character yet to go after.
              (cond ((equal from to) 0)
                    ((equal start to) (- extra steps))
                    (t (+ steps extra)))))
          0))))

(defun modal-insert-at-point (extra)
  "Go back to typing, with the shell's cursor EXTRA characters after the point.

It gets there with arrow keys, so it only works in the line that's being typed. If you're
elsewhere, the cursor stays. i calls this with 0, and a with 1."
  (let ((steps (if (modal-line-editor-p) (modal-steps-to-point extra) 0)))
    (modal-start-typing)
    ;; First, because in its command mode a shell can't go past the last character. Escape
    ;; took its cursor back by one, which a undoes.
    (when (modal-shell-waits (modal-state))
      (modal-wake-shell "a")
      (unless (zerop steps) (decf steps)))
    (loop repeat (abs steps)
          do (if (plusp steps)
                 (send-key "<right>" :code 79)
                 (send-key "<left>" :code 80)))))

(defcommand modal-insert ()
  (:label "Type here")
  "Go back to typing.

If you're in the line you're typing at the prompt, the shell's cursor goes to where you are, by
sending it arrow keys. If not, it stays where it was. The view goes to the bottom."
  (modal-insert-at-point 0))

(defcommand modal-append ()
  (:label "Type after this")
  "Go back to typing, after the character you're on.

That's if you're in the line you're typing at the prompt: the shell's cursor goes there, by
sending it arrow keys. If you're elsewhere, it stays where it was. The view goes to the bottom."
  (modal-insert-at-point 1))

(defun modal-line-edge (vi control)
  "Send the shell a key that goes to an end of the line that's being typed.

VI is the key to send if the shell has vi keys, \"I\" or \"A\". Otherwise it's CONTROL, the
number of a control character, 1 for Ctrl-A or 5 for Ctrl-E."
  (when (modal-line-editor-p)
    (cond ((or (not (eq :vi (modal-shell-keys))) (modal-program-runs-p))
           (send-bytes (vector control)))
          ((modal-shell-waits (modal-state)) (modal-wake-shell vi))
          (t (send-bytes (sb-ext:string-to-octets (format nil "~C~A" #\Escape vi)))))))

(defun modal-program-runs-p ()
  "Whether the shell of the current terminal is running a program, rather than waiting for you.

It's NIL if there's no shell."
  (let ((shell (terminal-shell *terminal*)))
    (and shell (shell-busy-p shell))))

(defcommand modal-insert-at-start ()
  (:label "Type at line start")
  "Go to the start of the line you're typing, and type there.

It doesn't matter where you are on screen. The shell gets Ctrl-A, or Escape and I if it has vi
keys, which *MODAL-SHELL-KEYS* says. A program that has the whole screen gets nothing."
  (modal-start-typing)
  (modal-line-edge "I" 1))

(defcommand modal-append-at-end ()
  (:label "Type at line end")
  "Go to the end of the line you're typing, and type there.

It doesn't matter where you are on screen. The shell gets Ctrl-E, or Escape and A if it has vi
keys, which *MODAL-SHELL-KEYS* says. A program that has the whole screen gets nothing."
  (modal-start-typing)
  (modal-line-edge "A" 5))

(defcommand modal-return ()
  (:label "Run line")
  "Send Return to the shell, and stay in normal mode.

That runs what's at the prompt, such as a line you pasted with p. If something is selected, it
isn't anymore."
  (modal-leave-visual)
  (setf (modal-shell-waits (modal-state)) nil) ; the next prompt starts out for typing
  (send-key "RET" :code 40))

(defun modal-start-visual (mode)
  "Start selecting in MODE, :VISUAL or :VISUAL-LINE, or stop if that's what you're doing.

If you're selecting in the other one, the ends of the selection stay."
  (let ((state (modal-state)))
    (cond ((eq mode (modal-mode state)) (modal-leave-visual))
          (t (setf (terminal-selection *terminal*) nil) ; the mouse's
             (with-modal-text
               (unless (modal-visual-p)
                 (setf (modal-anchor state) (modal-clamp (modal-point))))
               (setf (modal-mode state) mode)
               (modal-go (modal-point)))))
    (clear-message)))

(defcommand modal-visual ()
  (:label "Select characters")
  "Select characters, from here to where you go next.

Motions and text objects change the selection, y yanks it, and o goes to its other end. Pressed
again it stops selecting, and Escape does too. If you were selecting whole lines, it keeps the
selection's ends and goes by characters.

A selection made with the mouse goes away. The ends are in MODAL-ANCHOR and MODAL-POINT."
  (modal-start-visual :visual))

(defcommand modal-visual-lines ()
  (:label "Select lines")
  "Select whole lines, from this one to where you go next.

A line that wraps in a narrow window counts as one. Pressed again it stops selecting, and
Escape does too. If you were selecting characters, it keeps the selection's ends and takes the
whole lines around them."
  (modal-start-visual :visual-line))

(defcommand modal-other-end ()
  (:label "Other end")
  "Go to the other end of the selection.

The selection stays the same, and motions now change it from that end. The end you were at
becomes the MODAL-ANCHOR."
  (let* ((state (modal-state)) (place (modal-anchor state)))
    (with-modal-text
      (setf (modal-anchor state) (modal-point) (modal-goal state) nil)
      (modal-go place))))

(defcommand modal-digit ()
  (:label "Count")
  "Type a number, for how many times to do the next command.

Several digits make one number, up to 99999. For some commands it means something else: 12G
goes to row 12. It's in *MODAL-COUNT* until a command has used it, and MODAL-COUNT multiplies
it with the number typed before y.

It reads the digit from *THIS-KEY*, so it only works from a digit's key."
  (setf *modal-count* (min 99999 (+ (* 10 (or *modal-count* 0)) (parse-integer *this-key*)))
        *modal-unfinished* t))

(defcommand modal-zero ()
  (:label "Line start")
  "Go to the start of the line, or put a 0 after the number you're typing.

After 1, as in 10j, it's a digit, and works like MODAL-DIGIT. Otherwise it's
MODAL-LINE-BEGINNING, and after y it yanks from the start of the line to here."
  (if *modal-count* (modal-digit) (modal-line-beginning)))

(pushnew 'modal-digit *modal-motions*)
(pushnew 'modal-zero *modal-motions*)

;;; ---------------------------------------------------------------------------
;;; Keys. HANDLE-KEY looks in *PENDING-KEYMAP* before *GLOBAL-MAP*, so one of these maps
;;; goes there for as long as it takes to handle a key. That way sequences, help about
;;; keys and which-key work the same as for other keys.

(defvar *modal-normal-map* (make-keymap)
  "The keys in normal mode.

Add your own with DEFINE-KEYS, after loading the plugin:
  (define-keys *modal-normal-map* \"g s\" 'my-command)

A key that isn't here and has Ctrl, Option or Cmd does what it always does.")

(defvar *modal-visual-map* (make-keymap)
  "The keys while something is selected, besides the ones in normal mode.

A key that isn't here does what it does in *MODAL-NORMAL-MAP*.")

(defvar *modal-operator-map* (make-keymap)
  "The keys after y, besides motions: text objects, and y itself.

Of the keys in *MODAL-NORMAL-MAP*, only those for a command in *MODAL-MOTIONS* can follow y.")

;; So that help lists the keys of these commands, such as "<normal> y".
(loop for entry in '(("normal" . *modal-normal-map*) ("visual" . *modal-visual-map*)
                     ("after y" . *modal-operator-map*))
      do (pushnew entry *help-keymaps* :test 'equal))

(defun modal-map-for (key)
  "The keymap that says what KEY does now, or NIL if none does.

After y or while selecting, that mode's own keymap comes first, and then *MODAL-NORMAL-MAP*."
  (find-if (lambda (map) (lookup-key map key))
           (list* (cond (*modal-operator* *modal-operator-map*)
                        ((modal-visual-p) *modal-visual-map*)
                        (t *modal-normal-map*))
                  (list *modal-normal-map*))))

(defun modal-escape-p ()
  "Whether Escape goes to normal mode now, and not to the program.

*MODAL-ESCAPE* and *MODAL-SHELL-KEYS* decide that, along with what's running. It's NIL if
you've bound Escape to something else."
  (and *modal-escape*
       (null (lookup-key *global-map* "ESC"))
       (or (null (terminal-shell *terminal*))
           (if (modal-program-runs-p)
               (and (eq *modal-escape* :always) (not (full-screen-program-p)))
               (or (not (eq :vi (modal-shell-keys))) (eq *modal-escaped* *terminal*))))))

(defun modal-typed-key (original key arguments)
  "Handle KEY in insert mode: send Escape to the right place, and leave other keys alone.

ORIGINAL is HANDLE-KEY without this plugin, and ARGUMENTS are the rest of what it was called
with."
  (cond ((and (string= key "ESC") (not *pending-keymap*) (not *read-key-function*))
         (cond ((modal-escape-p)
                (let ((waits (eq *modal-escaped* *terminal*)))
                  (setf *modal-escaped* nil)
                  (call-command 'modal-normal)
                  (setf (modal-shell-waits (modal-state)) waits)))
               (t (setf *modal-escaped* (unless (modal-program-runs-p) *terminal*))
                  (apply original key arguments))))
        (t (setf *modal-escaped* nil)
           (apply original key arguments))))

(defun modal-handle-key (original key &rest arguments &key text modifiers &allow-other-keys)
  "Handle KEY in place of HANDLE-KEY, which this is the advice for.

ORIGINAL is that function without this plugin. It gets the key in insert mode, and while a
prompt or help is open. In the other modes, MODAL-RUN-KEY looks it up, unless a command such
as f waits for a character. TEXT is what the key types and MODIFIERS a list such as
(:control)."
  (cond ((or *minibuffer* *help*) (apply original key arguments))
        ((modal-insert-p)
         (modal-typed-key original key arguments))
        (t (setf *last-activity* (now) *modal-unfinished* nil)
           (let ((chord (intersection modifiers '(:control :meta :super))))
             (if *modal-reader*
                 (let ((reader (shiftf *modal-reader* nil)))
                   (when (and text (not chord))
                     (reporting-errors ("Modal") (funcall reader (char text 0)))))
                 (modal-run-key original key arguments chord)))
           (unless *modal-unfinished* (modal-forget)))))

(defun modal-run-key (original key arguments chord)
  "Do what KEY is for in normal or visual mode.

It puts the right keymap in *PENDING-KEYMAP* and leaves the rest to ORIGINAL, which is
HANDLE-KEY without this plugin. CHORD is true if the key has Ctrl, Option or Cmd. Then it
still works as usual if it isn't bound here, so Ctrl-C reaches the program. ARGUMENTS are
the rest of what HANDLE-KEY was called with."
  (let* ((map (or *pending-keymap* (modal-map-for key)))
         (binding (and map (lookup-key map key))))
    (cond ((and map *modal-operator* binding (not (hash-table-p binding))
                (not (member binding *modal-motions*))
                (not (where-is binding *modal-operator-map*)))
           ;; It can't follow y, so neither happens.
           (setf *pending-keymap* nil *pending-keys* ""))
          (map (setf *pending-keymap* map)
               (apply original key arguments)
               (when *pending-keymap* (setf *modal-unfinished* t)))
          ;; Ctrl-C and the like still reach the program.
          ((or chord *read-key-function* (lookup-key *global-map* key))
           (unless (or *read-key-function* (lookup-key *global-map* key))
             (setf (modal-shell-waits (modal-state)) nil)) ; Ctrl-C starts a new prompt
           (apply original key arguments))
          (t (message "~A isn't bound in normal mode. i goes back to typing" key)))))

(advise 'handle-key 'modal
        (lambda (original &rest arguments) (apply 'modal-handle-key original arguments)))

(defcommand modal-help ()
  (:label "List vim keys")
  "List the keys of normal and visual mode.

The keys after Space aren't in the list, because they're the leader key's: DESCRIBE-BINDINGS
has those. The keys are in *MODAL-NORMAL-MAP*, *MODAL-VISUAL-MAP* and *MODAL-OPERATOR-MAP*,
where DEFINE-KEY can add more."
  (flet ((lines (map)
           (binding-lines map :if (lambda (keys) (not (eql 0 (search "SPC " keys)))))))
    (show-help (format nil "Normal mode~2%~{~A~%~}~2%While selecting~2%~{~A~%~}~2%~
                            After y~2%~{~A~%~}"
                       (lines *modal-normal-map*) (lines *modal-visual-map*)
                       (lines *modal-operator-map*)))))

;;; ---------------------------------------------------------------------------
;;; Fitting in with the rest of Seance

(defun modal-active-p ()
  "Whether the current terminal is in normal or visual mode, so vim's keys work.

It's the opposite of MODAL-INSERT-P."
  (not (modal-insert-p)))

(defun modal-after-output (bytes)
  "Keep you on your text when the shell prints something. This is on *OUTPUT-HOOK*.

Once you've moved, new output doesn't push you out of view. When a program such as vim takes
the whole screen, or gives it back, it goes to insert mode, since that program's keys are
yours to type. BYTES is what was printed, which doesn't matter here."
  (declare (ignore bytes))
  (when (modal-active-p)
    (cond ((eq (modal-full-screen (modal-state)) (full-screen-program-p))
           (modal-follow-mark)
           (modal-follow-point))
          (t (setf (modal-shell-waits (modal-state)) nil)
             (modal-start-typing)))))

(add-hook *output-hook* 'modal-after-output)

(defun modal-close (terminal)
  "Forget about TERMINAL, which is closing. This is on *CLOSE-HOOK*.

It also frees the mark that libghostty-vt keeps for it."
  (let ((*terminal* terminal))
    (setf (modal-place (modal-state)) nil)
    (modal-set-mark)
    (remhash terminal *modal-states*)))

(add-hook *close-hook* 'modal-close)

(defun modal-scroll-view (original rows)
  "Scroll by ROWS, and take the point along if it goes out of view.

It's the advice for SCROLL-VIEW, and ORIGINAL is that without this plugin. In insert mode it
only scrolls."
  (cond ((modal-active-p)
         (setf (modal-place (modal-state)) (modal-point))
         (funcall original rows)
         (modal-follow-view))
        (t (funcall original rows))))

(advise 'scroll-view 'modal
        (lambda (original &rest arguments) (apply 'modal-scroll-view original arguments)))

(defun modal-scroll-view-to-bottom (original)
  "Scroll to the bottom, and go where the shell's cursor goes.

It's the advice for SCROLL-VIEW-TO-BOTTOM, and ORIGINAL is that without this plugin. While
you're selecting, the selection stays, and only its end moves into view."
  (when (modal-visual-p)
    (setf (modal-place (modal-state)) (modal-point)))
  (funcall original)
  (cond ((modal-visual-p) (modal-follow-view))
        ;; Something was sent to the shell, so go where its cursor goes.
        (t (modal-forget-place))))

(advise 'scroll-view-to-bottom 'modal
        (lambda (original) (funcall 'modal-scroll-view-to-bottom original)))

(defun modal-resize-terminal (original &rest arguments)
  "Resize the terminal, and stay on your text, which goes to other rows.

It's the advice for RESIZE-TERMINAL, and ORIGINAL is that without this plugin, which gets
ARGUMENTS. A selection doesn't last, since its other end has no mark."
  (apply original arguments)
  (modal-leave-visual)
  (when (modal-place (modal-state))
    (setf (modal-place (modal-state)) (modal-mark-place))
    (modal-follow-point)))

(advise 'resize-terminal 'modal
        (lambda (original &rest arguments) (apply 'modal-resize-terminal original arguments)))

(defun modal-selected-text (original)
  "The text that's selected here, so that COPY takes it too.

It's the advice for SELECTED-TEXT, and ORIGINAL is that without this plugin, for what's
selected with the mouse."
  (let ((region (modal-region (modal-state))))
    (if (and region (modal-visual-p))
        (with-modal-text
          (modal-region-text region (eq :visual-line (modal-mode (modal-state)))))
        (funcall original))))

(advise 'selected-text 'modal (lambda (original) (funcall 'modal-selected-text original)))

(defun modal-region-in-view (offset)
  "The part of the selection that's in view, as TERMINAL-SELECTION has it, or NIL.

OFFSET is the first row in view. Rows count from there in the result."
  (let ((region (modal-region (modal-state)))
        (last (1- (terminal-lines *terminal*))))
    (when region
      (destructuring-bind ((first-row first-column) (last-row last-column)) region
        (decf first-row offset)
        (decf last-row offset)
        (when (and (<= first-row last) (<= 0 last-row))
          (list (if (minusp first-row) (list 0 0) (list first-row first-column))
                (if (> last-row last)
                    (list last (1- (terminal-columns *terminal*)))
                    (list last-row last-column))))))))

(defun modal-draw-pane (original)
  "Draw the pane with the cursor where you are, and an outline where the shell's is.

It's the advice for DRAW-PANE, and ORIGINAL is that without this plugin. It changes the
terminal's cursor and selection for as long as that draws, and puts them back."
  (let ((place (modal-place (modal-state)))
        (cursor (terminal-cursor *terminal*))
        (selection (terminal-selection *terminal*))
        (offset (modal-view)))
    (if (modal-insert-p)
        (funcall original)
        (unwind-protect
             (progn
               (when place
                 (setf (terminal-cursor *terminal*)
                       (list (second place) (- (first place) offset))))
               (when (modal-visual-p)
                 (setf (terminal-selection *terminal*) (modal-region-in-view offset)))
               (let ((*cursor-color* (if (and (modal-visual-p)
                                              (equal *cursor-color* *selection-color*))
                                         ;; Some themes have one color for both.
                                         (mix *cursor-color* *background* 0.4)
                                         *cursor-color*)))
                 (funcall original))
               (when (and cursor (not (equal cursor (terminal-cursor *terminal*))))
                 (draw-outline (column-x (first cursor)) (row-y (second cursor))
                               *cell-width* *cell-height* *cursor-color*)))
          (setf (terminal-cursor *terminal*) cursor
                (terminal-selection *terminal*) selection)))))

(advise 'draw-pane 'modal (lambda (original) (funcall 'modal-draw-pane original)))

(defun modal-typed-so-far ()
  "What's been typed of a command that isn't complete, such as \"a3y, as a string.

It's \"\" if there's nothing. The bottom bar shows it."
  (format nil "~@[\"~A~]~@[~D~]~:[~;y~]~@[~D~]" *modal-register* *modal-operator-count*
          *modal-operator* *modal-count*))

(defun modal-mode-line (original)
  "The text of the bottom bar, with the mode in front, except in insert mode.

It's the advice for MODE-LINE, and ORIGINAL is that without this plugin."
  (if (modal-insert-p)
      (funcall original)
      (format nil "~A  ~@[~A  ~]~A"
              (substitute #\Space #\- (string (modal-mode (modal-state))))
              (let ((typed (modal-typed-so-far))) (when (string/= typed "") typed))
              (funcall original))))

(advise 'mode-line 'modal (lambda (original) (funcall 'modal-mode-line original)))

;;; ---------------------------------------------------------------------------
;;; The keys. Space and Ctrl-W share Seance's own keymaps, so what you add to
;;; *LEADER-MAP* is also after Space.

(define-keys *modal-normal-map*
  "SPC" *leader-map*
  "ESC" 'modal-normal
  "i" 'modal-insert
  "a" 'modal-append
  "I" 'modal-insert-at-start
  "A" 'modal-append-at-end
  "v" 'modal-visual
  "V" 'modal-visual-lines
  "y" 'modal-yank
  "Y" 'modal-yank-lines
  "p" 'modal-paste
  "P" 'modal-paste
  "\"" 'modal-register
  "RET" 'modal-return
  ":" 'execute-command)

(define-keys *modal-normal-map*
  "h" 'modal-left
  "j" 'modal-down
  "k" 'modal-up
  "l" 'modal-right
  "<left>" 'modal-left
  "<down>" 'modal-down
  "<up>" 'modal-up
  "<right>" 'modal-right
  "DEL" 'modal-left
  "0" 'modal-zero
  "^" 'modal-line-text-start
  "$" 'modal-line-end
  "<home>" 'modal-line-beginning
  "<end>" 'modal-line-end
  "w" 'modal-word
  "W" 'modal-big-word
  "e" 'modal-word-end
  "E" 'modal-big-word-end
  "b" 'modal-word-back
  "B" 'modal-big-word-back
  "{" 'modal-paragraph-back
  "}" 'modal-paragraph-forward
  "%" 'modal-matching-bracket
  "f" 'modal-find-character
  "F" 'modal-find-character-back
  "t" 'modal-until-character
  "T" 'modal-until-character-back
  ";" 'modal-find-again
  "," 'modal-find-again-back)

(define-keys *modal-normal-map*
  "/" 'modal-search-forward
  "?" 'modal-search-back
  "n" 'modal-search-next
  "N" 'modal-search-previous
  "*" 'modal-search-word-forward
  "#" 'modal-search-word-back)

(define-keys *modal-normal-map*
  "G" 'modal-last-line
  "H" 'modal-view-top
  "M" 'modal-view-middle
  "L" 'modal-view-bottom
  "C-d" 'modal-half-screen-down
  "C-u" 'modal-half-screen-up
  "C-f" 'modal-screen-down
  "C-b" 'modal-screen-up
  "<next>" 'modal-screen-down
  "<prior>" 'modal-screen-up
  "C-e" 'modal-scroll-line-down
  "C-y" 'modal-scroll-line-up)

(define-prefix *modal-normal-map* "g" "Go")

(define-keys *modal-normal-map*
  "g g" 'modal-first-line
  "g e" 'modal-word-end-back
  "g E" 'modal-big-word-end-back
  "g t" 'next-tab
  "g T" 'previous-tab
  "g ?" 'modal-help)

(define-prefix *modal-normal-map* "z" "Scroll")

(define-keys *modal-normal-map*
  "z t" 'modal-point-to-top
  "z z" 'modal-point-to-middle
  "z b" 'modal-point-to-bottom)

(when (hash-table-p (key-binding *leader-map* "w"))
  (define-key *modal-normal-map* "C-w" (key-binding *leader-map* "w")))

(loop for digit from 1 to 9
      do (define-key *modal-normal-map* (princ-to-string digit) 'modal-digit))

(define-key *modal-visual-map* "o" 'modal-other-end)
(define-key *modal-operator-map* "y" 'modal-yank-lines)

(dolist (map (list *modal-visual-map* *modal-operator-map*))
  (define-prefix map "i" "Inside")
  (define-prefix map "a" "Around")
  (loop for (keys inner around)
          in '(("w" modal-inner-word modal-a-word)
               ("W" modal-inner-big-word modal-a-big-word)
               ("p" modal-inner-paragraph modal-inner-paragraph)
               ("\"" modal-inner-double-quotes modal-a-double-quotes)
               ("'" modal-inner-single-quotes modal-a-single-quotes)
               ("`" modal-inner-backquotes modal-a-backquotes)
               ("(" modal-inner-parentheses modal-a-parentheses)
               (")" modal-inner-parentheses modal-a-parentheses)
               ("b" modal-inner-parentheses modal-a-parentheses)
               ("[" modal-inner-brackets modal-a-brackets)
               ("]" modal-inner-brackets modal-a-brackets)
               ("{" modal-inner-braces modal-a-braces)
               ("}" modal-inner-braces modal-a-braces)
               ("B" modal-inner-braces modal-a-braces)
               ("<" modal-inner-angles modal-a-angles)
               (">" modal-inner-angles modal-a-angles))
        do (define-key map (format nil "i ~A" keys) inner)
           (define-key map (format nil "a ~A" keys) around)))

;; Typing as always, the leader key and then Escape goes to normal mode, whatever is running.
(define-key *leader-map* "ESC" 'modal-normal)
