;;;; generate.lisp — build this plugin's themes.lisp from the themes Ghostty has now. Run
;;;; it again whenever you want newer ones, then Cmd-X reload-plugin in Seance:
;;;;
;;;;   sbcl --script generate.lisp             download the ones Ghostty's newest code uses
;;;;   sbcl --script generate.lisp FOLDER...   use the theme files in these folders instead
;;;;
;;;; It ends by saying which themes are new, changed or gone. If a download fails,
;;;; themes.lisp stays as it was. The plugin itself doesn't load this file.

(require :asdf)
(setf sb-impl::*default-external-format* :utf-8)

(defparameter *ghostty-source*
  "https://raw.githubusercontent.com/ghostty-org/ghostty/main/build.zig.zon"
  "The file in which Ghostty says where it gets its themes.")

(defparameter *theme-address* "https://deps.files.ghostty.org/ghostty-themes-"
  "How the address of the themes starts in that file.")

(defparameter *output* (merge-pathnames "themes.lisp" *load-truename*)
  "The file this writes, next to this one. The plugin loads it.")

(defparameter *keys*
  '(("background" . :background) ("foreground" . :foreground)
    ("cursor-color" . :cursor) ("cursor-text" . :cursor-text)
    ("selection-background" . :selection) ("selection-foreground" . :selection-text)
    ("0" . :black) ("1" . :red) ("2" . :green) ("3" . :yellow)
    ("4" . :blue) ("5" . :magenta) ("6" . :cyan) ("7" . :white)
    ("8" . :bright-black) ("9" . :bright-red) ("10" . :bright-green)
    ("11" . :bright-yellow) ("12" . :bright-blue) ("13" . :bright-magenta)
    ("14" . :bright-cyan) ("15" . :bright-white))
  "What Ghostty calls each color, and what Seance does, in the order to write them.")

(defun plain-letter (character)
  "CHARACTER, or an ASCII letter for one that Unicode doesn't split into letter and accent."
  (case character (#\ł #\l) (#\ŋ #\n) (t character)))

(defun theme-name (title)
  "TITLE as a keyword's name: \"Black Metal (Bathory)\" is black-metal-bathory."
  (let ((words '()) (word '()))
    (flet ((end-word ()
             (when word (push (coerce (reverse word) 'string) words))
             (setf word '())))
      (loop for each across (sb-unicode:normalize-string (string-downcase title) :nfkd)
            for character = (plain-letter each)
            do (cond ((find character "'.")) ; Jack O' Lantern, U.S. Navy
                     ((eq (sb-unicode:general-category character) :mn)) ; an accent
                     ((or (char= character #\+)
                          (and (alphanumericp character) (< (char-code character) 128)))
                      (push character word))
                     ((alphanumericp character)
                      (error "No plain letter for ~A in ~A" character title))
                     (t (end-word))))
      (end-word))
    (format nil "~{~A~^-~}" (reverse words))))

(defun trim (text)
  "TEXT without spaces and quotes at both ends."
  (string-trim " '\"" text))

(defun hex-color-p (text)
  "Whether TEXT is a color written like \"#ff8800\"."
  (and (= 7 (length text)) (char= #\# (char text 0))
       (every (lambda (character) (digit-char-p character 16)) (subseq text 1))))

(defun read-theme (file)
  "The colors in FILE as an alist from Ghostty's names. An error if one is missing."
  (let ((colors (loop for line in (uiop:read-file-lines file)
                      for parts = (mapcar #'trim (uiop:split-string line :separator "="))
                      collect (if (string= (first parts) "palette")
                                  (cons (second parts) (third parts))
                                  (cons (first parts) (second parts))))))
    (loop for (key) in *keys*
          unless (hex-color-p (cdr (assoc key colors :test #'equal)))
            do (error "it has no usable color for ~A" key))
    colors))

(defun title-of (file)
  "FILE's name, all of it: in Hopscotch.256 the end isn't a file type."
  (let ((native (uiop:native-namestring file)))
    (subseq native (1+ (position #\/ native :from-end t)))))

;;; ---------------------------------------------------------------------------
;;; Getting the themes

(defun run (&rest command)
  "Run COMMAND and return what it prints. An error if it fails."
  (uiop:run-program command :output :string :error-output :interactive))

(defun theme-archive-address ()
  "Where Ghostty's newest code gets its themes."
  (let* ((text (run "curl" "-fsSL" *ghostty-source*))
         (start (or (search *theme-address* text)
                    (error "Ghostty's build.zig.zon no longer says where its themes are.")))
         (end (position #\" text :start start)))
    (subseq text start end)))

(defun call-with-download (function)
  "Call FUNCTION with a folder that has Ghostty's themes, and delete it afterwards."
  (let ((address (theme-archive-address))
        (folder (uiop:ensure-directory-pathname
                 (string-right-trim '(#\Newline) (run "mktemp" "-d")))))
    (unwind-protect
         (let ((archive (uiop:native-namestring (merge-pathnames "themes.tgz" folder))))
           (format t "Downloading ~A~%" address)
           (run "curl" "-fsSL" "-o" archive address)
           (run "tar" "-xzf" archive "-C" (uiop:native-namestring folder))
           (funcall function (merge-pathnames "ghostty/" folder)))
      (uiop:delete-directory-tree folder :validate t))))

(defun collect-themes (folders)
  "A table from a theme's name to its text for themes.lisp. One that can't be used is
skipped, with a line that says why, so it doesn't hold up the others."
  (let ((themes (make-hash-table :test 'equal))
        (titles (make-hash-table :test 'equal)))
    (dolist (folder folders themes)
      (dolist (file (sort (uiop:directory-files (uiop:ensure-directory-pathname folder))
                          #'string< :key #'title-of))
        (let ((title (title-of file)))
          (handler-case
              ;; The title goes in a comment, which a second line would end.
              (let* ((name (if (every #'graphic-char-p title)
                               (theme-name title)
                               (error "its name isn't plain text")))
                     (other (gethash name titles)))
                (cond ((null other)
                       (setf (gethash name themes) (theme-text name title (read-theme file))
                             (gethash name titles) title))
                      ((string/= title other)
                       (error "~A is already called :~A" other name))))
            (error (problem) (format t "Skipped ~S: ~A~%" title problem))))))))

;;; ---------------------------------------------------------------------------
;;; Writing themes.lisp

(defun theme-text (name title colors)
  "The DEFINE-THEME form for the theme NAME, as text. TITLE, what Ghostty calls it, goes in a
comment. COLORS are from READ-THEME."
  (with-output-to-string (stream)
    (format stream "(define-theme :~A~60T; ~A" name title)
    (loop for (key . keyword) in *keys*
          for column from 0
          do (format stream "~:[ ~;~%  ~]~(~S~) ~S"
                     (member column '(0 4 6 10 14 17 20))
                     keyword (string-downcase (cdr (assoc key colors :test #'equal)))))
    (format stream ")")))

(defun earlier-themes ()
  "The themes in themes.lisp now, in a table like that of COLLECT-THEMES."
  (let ((themes (make-hash-table :test 'equal))
        (start "(define-theme :"))
    (when (probe-file *output*)
      (loop with name and lines
            for line in (append (uiop:read-file-lines *output*) '(""))
            do (cond ((uiop:string-prefix-p start line)
                      (setf name (subseq line (length start) (position #\Space line :start 14))
                            lines (list line)))
                     ((and name (string= line ""))
                      (setf (gethash name themes) (format nil "~{~A~^~%~}" (reverse lines))
                            name nil))
                     (name (push line lines)))))
    themes))

(defun sorted-names (themes)
  "The names in THEMES, a table like that of COLLECT-THEMES, in alphabetical order."
  (sort (loop for name being the hash-keys of themes collect name) #'string<))

(defun write-themes (themes)
  "Write THEMES, a table like that of COLLECT-THEMES, to *OUTPUT*, in place of what was there."
  (with-open-file (stream *output* :direction :output :if-exists :supersede)
    (format stream ";;;; themes.lisp — the themes that Ghostty comes with. generate.lisp ~
                    wrote this file, so~%;;;; run that again instead of changing it.~2%~
                    (in-package :seance)~%")
    (dolist (name (sorted-names themes))
      (format stream "~%~A~%" (gethash name themes)))))

(defun print-changes (before after)
  "Say how the themes in AFTER differ from the ones in BEFORE."
  (flet ((list-names (label names)
           (when names (format t "~A (~D): ~{~A~^, ~}~%" label (length names) names))))
    (format t "~D themes in ~A~%" (hash-table-count after) (uiop:native-namestring *output*))
    (when (plusp (hash-table-count before))
      (list-names "New" (remove-if (lambda (name) (gethash name before)) (sorted-names after)))
      (list-names "Changed" (remove-if (lambda (name)
                                         (let ((old (gethash name before)))
                                           (or (null old) (string= old (gethash name after)))))
                                       (sorted-names after)))
      (list-names "Gone" (remove-if (lambda (name) (gethash name after))
                                    (sorted-names before))))))

(defun generate (folders)
  "Write the themes in FOLDERS to *OUTPUT*, and say what changed. An error if there are none, and
then the file stays as it was."
  (let ((before (earlier-themes))
        (after (collect-themes folders)))
    (when (zerop (hash-table-count after))
      (error "There are no themes in ~{~A~^, ~}." folders))
    (write-themes after)
    (print-changes before after)))

(handler-case
    (let ((folders (uiop:command-line-arguments)))
      (if folders
          (generate folders)
          (call-with-download (lambda (folder) (generate (list folder))))))
  (error (problem)
    (format *error-output* "~A~%themes.lisp is as it was.~%" problem)
    (uiop:quit 1)))
