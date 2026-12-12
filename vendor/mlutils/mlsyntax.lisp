(in-package "MLUTILS")


;;;; [ ] -- Partial application

(defun positional-argument-index (symbol)
  "If `symbol` refers to a positional argument of a [ ] lambda, return its
1-based index: N for a symbol named %N (N being a positive integer), and 1
for a symbol named % or _.  Otherwise, return NIL."
  (let ((name (symbol-name symbol)))
    (cond ((or (string= name "%") (string= name "_")) 1)
          ((and (> (length name) 1)
                (char= (char name 0) #\%)
                (every #'digit-char-p (subseq name 1)))
           (let ((n (parse-integer name :start 1)))
             (and (plusp n) n))))))
#+#:excluded (positional-argument-index '%3)
#+#:excluded (positional-argument-index '%0)
#+#:excluded (positional-argument-index '%&)
#+#:excluded (positional-argument-index '_)

(defun maximum-positional-argument-index (form)
  "Return the highest positional argument index (see POSITIONAL-ARGUMENT-INDEX)
of the symbols occurring anywhere inside `form`, or 0 if there is none.

LAMBDA forms produced by nested [ ] expressions (i.e. the ones whose lambda
list contains %&) are skipped: the symbols inside them refer to the arguments
of the inner lambda, not the outer one."
  (let ((maximum 0)
        (rest (intern "%&")))
    (labels ((walk (x)
               (typecase x
                 (symbol (let ((n (positional-argument-index x)))
                           (when (and n (> n maximum))
                             (setf maximum n))))
                 (cons (unless (and (eq (car x) 'lambda)
                                    (consp (cdr x))
                                    (listp (cadr x))
                                    (member rest (cadr x)))
                         (walk (car x))
                         (walk (cdr x)))))))
      (walk form))
    maximum))
#+#:excluded (maximum-positional-argument-index '(foo %2 (bar %5) . %3))

(defun opening-braket-reader (stream char)
  "Reader for the [ macro character: reads forms up to the matching ], and
emits a LAMBDA expression whose body is the list of those forms.

    [fn arg1 arg2 ...]  =>  (lambda (...) (fn arg1 arg2 ...))

Inside the brackets, the arguments of the generated lambda are accessible
via the following symbols:

- `_`, `%`, or `%1`: the first argument
- `%2`, `%3`, ..., `%n`: the second, third, ..., n-th argument
- `%&`: the list of the arguments after the highest positional one
  referenced (all of them, if none of the above is referenced)

All arguments are optional: missing ones default to NIL, and extra ones
are collected into `%&`.

[ ] expressions can be nested; inside the inner one, the symbols above refer
to the arguments of the inner lambda.

Examples:

    (mapcar [* % 2] (list 1 2 3))
    ;; => (2 4 6)

    (reduce [+ %1 %2] (list 1 2 3))
    ;; => 6

    (funcall [list %3 %1] :a :b :c)
    ;; => (:C :A)

    (funcall [list* %1 %&] :a :b :c)
    ;; => (:A :B :C)

    (funcall [apply #'+ %&] 1 2 3)
    ;; => 6

    (funcall [mapcar [* % 10] %&] 1 2)
    ;; => (10 20)

[ is registered as a non-terminating macro character, so a [ in the middle of
a token is a plain constituent: `foo[` reads as the symbol `FOO[`."
  (declare (ignore char))
  (let* ((body (read-delimited-list #\] stream t))
         (arity (maximum-positional-argument-index body))
         (args (loop for i from 1 to arity collect (intern (format nil "%~d" i))))
         (rest (intern "%&"))
         (arg0% (intern "%"))
         (arg0_ (intern "_")))
    `(lambda (&optional ,@args &rest ,rest)
       (declare (ignorable ,@args ,rest))
       ,(if args
            `(let ((,arg0% ,(first args))
                   (,arg0_ ,(first args)))
               (declare (ignorable ,arg0% ,arg0_))
               ,body)
            body))))


;;;; ~ -- Dot chains

(defun dot-chain-start-char-p (char)
  "Return T if `char`, following a ~, starts a dot chain."
  (and char
       (or (alphanumericp char)
           (find char "_%*&"))))

(defun dot-chain-delimiter-p (char)
  "Return T if `char` terminates a dot chain segment: a dot, whitespace, or
a terminating macro character of the current readtable."
  (or (char= char #\.)
      (member char '(#\Space #\Tab #\Newline #\Return #\Page #\Linefeed))
      (multiple-value-bind (function non-terminating-p) (get-macro-character char)
        (and function (not non-terminating-p)))))

(defun read-dot-chain-segment (stream)
  "Read characters from `stream` up to (and excluding) the next dot chain
delimiter (see DOT-CHAIN-DELIMITER-P), and return the Lisp object they
denote."
  (let ((text (with-output-to-string (s)
                (loop for char = (peek-char nil stream nil nil)
                      while (and char (not (dot-chain-delimiter-p char)))
                      do (write-char (read-char stream) s)))))
    (when (zerop (length text))
      (error "Empty segment in ~~ dot chain."))
    (read-from-string text)))
#+#:excluded (with-input-from-string (s "foo.bar") (read-dot-chain-segment s))
#+#:excluded (with-input-from-string (s "foo bar") (read-dot-chain-segment s))
#+#:excluded (with-input-from-string (s "foo)") (read-dot-chain-segment s))
#+#:excluded (with-input-from-string (s "foo(x)") (read-dot-chain-segment s))
#+#:excluded (with-input-from-string (s "foo") (read-dot-chain-segment s))

(defun tilde-reader (stream char)
  "Reader for the ~ macro character: reads a dot chain, and emits nested
function calls, each segment being applied to the result of the previous
one.

    ~a.b.c  =>  (c (b a))
    ~a      =>  a

A dot chain ends at the first whitespace or terminating macro character
(parentheses, ], semicolon, double quote, quote, backquote, or comma).  Each segment is read with
READ-FROM-STRING, so it can be any object whose printed representation
contains none of those characters, nor a dot (e.g. `~foo.1` reads as
`(1 FOO)`); in practice, segments are symbols.

Examples:

    ~person.name               ;; => (NAME PERSON)
    (setf ~person.name \"Bob\")  ;; => (SETF (NAME PERSON) \"Bob\")
    ~config.db.host            ;; => (HOST (DB CONFIG))
    [~%.address.city]          ;; => (LAMBDA (...) ... (CITY (ADDRESS %)))

~ is processed as a dot chain only when followed by an alphanumeric
character, or by one of the characters in `\"_%*&\"`; otherwise, the token is read
with the standard syntax, so symbols such as `~>` and `~>>` keep on working.

~ is registered as a non-terminating macro character, so a ~ in the middle of
a token is a plain constituent: `foo~bar` still reads as a single symbol."
  (unless (dot-chain-start-char-p (peek-char nil stream nil nil))
    (let ((*readtable* (copy-readtable)))
      (set-syntax-from-char #\~ #\~ *readtable* (copy-readtable nil))
      (unread-char char stream)
      (return-from tilde-reader (values (read stream t nil t)))))
  (let ((result (read-dot-chain-segment stream)))
    (loop while (eql (peek-char nil stream nil nil) #\.)
          do (read-char stream) ; consume the dot
          do (setf result (list (read-dot-chain-segment stream) result)))
    result))


;;;; #; -- End of file

(defun sharp-semicolon-reader (stream sub-char numarg)
  "Reader for the #; dispatch macro character: discards everything from #;
up to the end of `stream`, like Perl's `__END__`.

Use it to stop LOAD or COMPILE-FILE from going past a certain point of a
file, e.g. to keep scratch code or notes at the bottom of it.

Note: this is *not* the Scheme / Racket datum comment, which skips the next
form only; `(list #; 1 2)` signals an END-OF-FILE error."
  (declare (ignore sub-char numarg))
  (loop :while (read-line stream nil nil))
  (values))


;;;; Readtable

;; https://stackoverflow.com/questions/30699851/what-does-the-non-terminating-p-argument-of-set-macro-character-do
(named-readtables:defreadtable :mlutils-syntax
  "The standard readtable, extended with:

- `[` and `]`, for partial application (see OPENING-BRAKET-READER)
- `~`, for dot chains (see TILDE-READER)
- `#;`, to discard the rest of the file (see SHARP-SEMICOLON-READER)

Enable it with:

    (named-readtables:in-readtable :mlutils-syntax)"
  (:merge :standard)
  ;; set NON-TERMINATING-P so that LASS e[prop] syntax
  ;; keeps on working as expected
  (:macro-char #\[ #'opening-braket-reader t)
  (:macro-char #\] (get-macro-character (char ")" 0)))
  (:macro-char #\~ 'tilde-reader t)
  (:dispatch-macro-char #\# #\; #'sharp-semicolon-reader)
  #+#:excluded (:macro-char #\" #'pythonic-string-reader::read-multiline-string t)
  )
