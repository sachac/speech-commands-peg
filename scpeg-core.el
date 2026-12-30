;;; -*- lexical-binding: t -*-

;; [[file:../../sync/orgzly/posts.org::*Emacs: Baby steps to parsing voice commands with peg.el][Emacs: Baby steps to parsing voice commands with peg.el:7]]
(defun scpeg-command-p (text)
  "Return non-nil if TEXT can be parsed by `scpeg-command'."
	(with-temp-buffer
		(insert text)
		(goto-char (point-min))
		(condition-case nil
				(peg-parse scpeg-command)
			(error nil))))
;; Emacs: Baby steps to parsing voice commands with peg.el:7 ends here

;; [[file:../../sync/orgzly/posts.org::*Emacs: Baby steps to parsing voice commands with peg.el][Emacs: Baby steps to parsing voice commands with peg.el:9]]
(defun scpeg-run (text)
	"Try to run commands in TEXT.
Return TEXT if not parsed. This function can be added to `whisper-insert-text-at-point'."
	(interactive "MCommand: ")
	(let ((result (scpeg-evaluate text)))
		(cond
		 ((null result) text)
		 ((eq result t) nil) 								; parsed, no return
		 ((listp result)
			(eval (car result) t)
			nil))))
;; Emacs: Baby steps to parsing voice commands with peg.el:9 ends here

;; [[file:../../sync/orgzly/posts.org::*Emacs: Baby steps to parsing voice commands with peg.el][Emacs: Baby steps to parsing voice commands with peg.el:11]]
(defun scpeg-evaluate (text)
	"Try to run commands in TEXT. Return the stack."
	(with-temp-buffer
		(insert text)
		(goto-char (point-min))
		(let ((case-fold-search t))
			(peg-run (peg scpeg-command)))))
;; (scpeg-run "Hello world")
;; Emacs: Baby steps to parsing voice commands with peg.el:11 ends here

;; [[file:../../sync/orgzly/posts.org::*Emacs: Baby steps to parsing voice commands with peg.el][Emacs: Baby steps to parsing voice commands with peg.el:12]]
(define-peg-rule sp () (+ (or " " "," "-" "." "!")))
;; Emacs: Baby steps to parsing voice commands with peg.el:12 ends here

;; [[file:../../sync/orgzly/posts.org::*Emacs: Baby steps to parsing voice commands with peg.el][Emacs: Baby steps to parsing voice commands with peg.el:14]]
(define-peg-rule phrase () (substring (+ (any))))
;; Emacs: Baby steps to parsing voice commands with peg.el:14 ends here

;; [[file:../../sync/orgzly/posts.org::*Emacs: Baby steps to parsing voice commands with peg.el][Emacs: Baby steps to parsing voice commands with peg.el:16]]
(define-peg-rule sign () (or "+" "-" ""))
(define-peg-rule digit () [0-9])
;; Emacs: Baby steps to parsing voice commands with peg.el:16 ends here

;; [[file:../../sync/orgzly/posts.org::*Emacs: Baby steps to parsing voice commands with peg.el][Emacs: Baby steps to parsing voice commands with peg.el:19]]
(eval-and-compile
	(defconst scpeg-number-words
		'(("sixty" . 60)
			("seventy" . 70)
			("eighty" . 80)
			("ninety" . 90)
			("fourteen" . 14)
			("sixteen" . 16)
			("seventeen" . 17) ("eighteen" . 18) ("nineteen" . 19)
			("zero" . 0) ("one" . 1) ("two" . 2) ("three" . 3) ("four" . 4)
			("five" . 5) ("six" . 6) ("seven" . 7) ("eight" . 8) ("nine" . 9)
			("ten" . 10) ("eleven" . 11) ("twelve" . 12) ("thirteen" . 13)
			("fifteen" . 15)
			("twenty" . 20)
			("thirty" . 30)
			("forty" . 40)
			("fifty" . 50)

			("hundred" . 100)
			("thousand" . 1000)
			("million" . 1000000))
		"Spelled-out numbers."))

;; sort :key is Emacs 30+, very handy
(defmacro sc-define-dictionary (name alist)
	"Define a dictionary rule named NAME for ALIST."
	(let ((keys (sort (mapcar #'car (symbol-value alist)) :key #'length :reverse t)))
		`(define-peg-rule ,name () (substring (or
																					 ,@keys))
											;; weirdness to get around ` handling in define-peg-rule
											,(list '\` `(s -- (cdr (assoc-string s ,alist t)))))))

(sc-define-dictionary number-word scpeg-number-words)
(define-peg-rule number ()
		(or
		 (and (substring (and sign digit (* digit)))
					`(number -- (string-to-number number)))
		 number-word))

(let ((case-fold-search t))
	(cl-assert
	 (equal
		(with-temp-buffer
			(insert "four")
			(goto-char (point-min))
			(peg-run (peg number)))
		'(4))))
;; Emacs: Baby steps to parsing voice commands with peg.el:19 ends here

;; [[file:../../sync/orgzly/posts.org::*Emacs: Baby steps to parsing voice commands with peg.el][Emacs: Baby steps to parsing voice commands with peg.el:20]]
(defun scpeg-parse-number-words (values)
	"Combine VALUES into one number."
	(let ((total 0)
				(current 0))
		(dolist (v values)
			(cond
			 ((< v 100) (incf current v))
			 ((= v 100) (setq current (* (max current 1) 100)))
			 ;; more than 100
			 (t (setq total (+ total (* (max current 1) v))
								current 0))))
		(+ total current)))

(define-peg-rule
		compound-number-words ()
		(list number-word (* sp (opt "and" sp) number-word))
		`(numbers --
							(scpeg-parse-number-words numbers)
							))
(define-peg-rule number ()
								 (or
									(and (substring (and sign digit (* digit)))
											 `(number -- (string-to-number number)))
									compound-number-words))
;; Emacs: Baby steps to parsing voice commands with peg.el:20 ends here

;; [[file:../../sync/orgzly/posts.org::*Emacs: More steps towards parsing voice commands with peg.el][Emacs: More steps towards parsing voice commands with peg.el:3]]
(require 'peg)
(eval-and-compile
	(defun scpeg-expand-pattern (pattern)
		"Return PATTERN with sp in between literal words and components."
		(cond
		 ((stringp pattern)
			(let ((words (split-string pattern " +")))
				(cons (car words)
							(seq-mapcat (lambda (o)
														(list 'sp o))
													(cdr words)))))
		 ((and pattern (listp pattern) (seq-every-p #'stringp pattern))
			(scpeg-voice-expand-pattern (string-join pattern " ")))
		 ((symbolp pattern) (list pattern))
		 ((and pattern (listp pattern))
			(cond
			 ((eq (car pattern) 'or)
				pattern)												; TODO: expand subpatterns
			 ((= (length pattern) 1)
				(scpeg-expand-pattern (car pattern)))
			 (t
				(append
				 (scpeg-expand-pattern (car pattern))
				 (seq-mapcat (lambda (o)
											 (list 'sp				; TODO: expand subpatterns
														 o))
										 (cdr pattern)))))))))

(ert-deftest scpeg-expand-pattern ()
	"Test `scpeg-expand-pattern'."
	(should (equal (scpeg-expand-pattern '("kill" (or "lines" "line")))
								 '("kill" sp (or "lines" "line"))))
	(should (equal (scpeg-expand-pattern '(or "lines" "line"))
								 '(or "lines" "line")))
	(should (equal (scpeg-expand-pattern "hello")
								 '("hello")))
	(should (equal (scpeg-expand-pattern '("hello"))
								 '("hello")))
	(should (equal (scpeg-expand-pattern "hello world")
								 '("hello" sp "world")))
	(should (equal (scpeg-expand-pattern '("hello world"))
								 '("hello" sp "world")))
	(should (equal (scpeg-expand-pattern '("hello" "world"))
								 '("hello" sp "world")))
	(should (equal (scpeg-expand-pattern '("row" number))
								 '("row" sp number))))

(eval-and-compile
	(defun scpeg-get-args (pattern)
		"Return a list of arguments in PATTERN aside from sp, literals, and operators."
		(when (listp pattern)
			(seq-keep
			 (lambda (o)
				 (cond
					((or (stringp o)
							 (member o '(or opt)))
					 nil)
					((symbolp o)
					 o)
					((and (consp o)
								(symbolp (car o)))
					 (car o))))
			 pattern))))

(ert-deftest scpeg-get-args ()
	"Test `scpeg-get-args'."
	(should (equal (scpeg-get-args "test")
								 nil))
	(should (equal (scpeg-get-args '("test" number))
								 '(number)))
	(should (equal (scpeg-get-args '("test" (number1 number) "and" (number2 number)))
								 '(number1 number2))))
;; Emacs: More steps towards parsing voice commands with peg.el:3 ends here

;; [[file:../../sync/orgzly/posts.org::*Emacs: More steps towards parsing voice commands with peg.el][Emacs: More steps towards parsing voice commands with peg.el:6]]
(defvar scpeg-commands nil "List of commands.")

(eval-and-compile
	(defun scpeg--split-keywords-rest (declaration-args)
    "Split DECLARATION-ARGS into keyword arguments and rest arguments.

Keyword arguments are assumed to occur first.  Returns a cons-cell with
the car being a plist of the keyword arguments and the cdr the rest
arguments.

Copied from `phony--split-keywords-rest'."
    (let ((arguments nil))
      (while (keywordp (car declaration-args))
        (push (seq-take declaration-args 2) arguments)
        (setq declaration-args (seq-drop declaration-args 2)))
      (cons (apply #'append arguments) declaration-args))))

(defmacro scpeg-defun (name pattern &rest rest)
	"Define a command that you can call by voice or plain text.

NAME is the unquoted name of the rule.

When PATTERN is matched, BODY is evaluated. The value of matching the
procedure is the value returned by BODY.

REST can include the following keywords:
:depth N - follows the same meaning as `add-hook'
  (-100 to 100, default 0, lower numbers are checked first)"
	(declare (indent 2)
					 (doc-string 3))
	(let* ((doc (and (stringp (car rest)) (pop rest)))
				 (args (scpeg-get-args pattern))
				 (split-arguments (scpeg--split-keywords-rest rest))
				 (params (car split-arguments))
				 (body (cdr split-arguments))
				 ;; make the arguments available
				 (bindings (mapcar (lambda (o) (list o (list '\, o)))
													 args))
				 (form (list '\` `(let ,bindings ,@body))))
		`(progn
			 (add-hook 'scpeg-commands (quote ,name) ,(plist-get params :depth))
			 (define-peg-rule
					 ,name ()
					 ,@(scpeg-expand-pattern pattern)
					 ,(list '\`
									`(,@args -- ,form)))
			 (define-peg-rule scpeg-command () (or ,@scpeg-commands)))))

(provide 'scpeg-core)
;; Emacs: More steps towards parsing voice commands with peg.el:6 ends here
