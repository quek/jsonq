(in-package :jsonq)

;;; JSON のパーサー。
;;; Lisp の reader (read) は使わない。#1= や #p のような reader の構文を
;;; 外部からの入力で使えてしまうため。

(defparameter *max-depth* 128
  "配列・オブジェクトの入れ子の上限。")

(defparameter *max-number-length* 64
  "数値 1 つの文字数の上限。")

(defparameter *max-exponent* 1000
  "数値の指数部の絶対値の上限。")

(define-condition json-reader-error (error)
  ((message :initarg :message :initform "Invalid JSON!"))
  (:report (lambda (condition stream)
             (write-string (slot-value condition 'message) stream))))

(define-condition json-invalid-token-error (json-reader-error)
  ())

(defun json-error (control &rest args)
  (error 'json-reader-error :message (apply #'format nil control args)))

(defgeneric to-lisp (x)
  (:method (x)
    x))

(declaim (inline json-whitespace-p))
(defun json-whitespace-p (char)
  (member char '(#\space #\tab #\lf #\cr)))

(defun skip-whitespace (stream)
  (loop for c = (peek-char nil stream nil nil)
        while (and c (json-whitespace-p c))
        do (read-char stream)))

(defun next-char (stream)
  (or (read-char stream nil nil)
      (json-error "Unexpected end of JSON!")))

(defun read-value (stream depth)
  (skip-whitespace stream)
  (let ((c (peek-char nil stream nil nil)))
    (cond ((null c)
           (json-error "Unexpected end of JSON!"))
          ((char= c #\{)
           (read-obj stream depth))
          ((char= c #\[)
           (read-arr stream depth))
          ((char= c #\")
           (read-str stream))
          ((or (char= c #\-) (char<= #\0 c #\9))
           (read-number stream))
          ((char<= #\a c #\z)
           (read-literal stream))
          (t
           (error 'json-invalid-token-error
                  :message (format nil "Invalid token ~a!" c))))))

(defun read-literal (stream)
  (let ((token (with-output-to-string (out)
                 (loop for c = (peek-char nil stream nil nil)
                       for length from 0
                       while (and c (char<= #\a c #\z) (< length 6))
                       do (write-char (read-char stream) out)))))
    (cond ((string= token "true") t)
          ((string= token "false") nil)
          ((string= token "null") nil)
          (t (error 'json-invalid-token-error
                    :message (format nil "Invalid token ~a!" token))))))

(defun read-obj (stream depth)
  (when (>= depth *max-depth*)
    (json-error "JSON is nested too deeply!"))
  (read-char stream)                    ; {
  (let ((values nil)
        (keys (make-hash-table :test 'equal)))
    (skip-whitespace stream)
    (if (eql (peek-char nil stream nil nil) #\})
        (read-char stream)
        (loop
          (skip-whitespace stream)
          (unless (eql (peek-char nil stream nil nil) #\")
            (json-error "Object key must be a string!"))
          (let ((key (read-str stream)))
            (skip-whitespace stream)
            (unless (char= (next-char stream) #\:)
              (json-error "Expected : after object key!"))
            (let ((value (read-value stream (1+ depth)))
                  (cons (gethash key keys)))
              ;; 同じキーが複数あるときは、最初の位置のまま後の値で上書きする。
              (if cons
                  (setf (cdr cons) value)
                  (push (setf (gethash key keys) (cons key value)) values))))
          (skip-whitespace stream)
          (let ((c (next-char stream)))
            (cond ((char= c #\}) (return))
                  ((char= c #\,))
                  (t (json-error "Expected , or } in object!"))))))
    (make-obj :values (nreverse values))))

(defun read-arr (stream depth)
  (when (>= depth *max-depth*)
    (json-error "JSON is nested too deeply!"))
  (read-char stream)                    ; [
  (let ((values nil))
    (skip-whitespace stream)
    (if (eql (peek-char nil stream nil nil) #\])
        (read-char stream)
        (loop
          (push (read-value stream (1+ depth)) values)
          (skip-whitespace stream)
          (let ((c (next-char stream)))
            (cond ((char= c #\]) (return))
                  ((char= c #\,))
                  (t (json-error "Expected , or ] in array!"))))))
    (make-arr :values (nreverse values))))

(defun read-hex4 (stream)
  (loop with code = 0
        repeat 4
        do (setf code (+ (* code 16)
                         (or (digit-char-p (next-char stream) 16)
                             (json-error "Invalid \\u escape!"))))
        finally (return code)))

(defun read-unicode-escape (stream)
  (let ((code (read-hex4 stream)))
    (cond ((<= #xD800 code #xDBFF)
           ;; サロゲートペア
           (unless (and (char= (next-char stream) #\\)
                        (char= (next-char stream) #\u))
             (json-error "Invalid surrogate pair!"))
           (let ((low (read-hex4 stream)))
             (unless (<= #xDC00 low #xDFFF)
               (json-error "Invalid surrogate pair!"))
             (code-char (+ #x10000
                           (ash (- code #xD800) 10)
                           (- low #xDC00)))))
          ((<= #xDC00 code #xDFFF)
           (json-error "Invalid surrogate pair!"))
          (t
           (code-char code)))))

(defun read-str (stream)
  (read-char stream)                    ; "
  (with-output-to-string (out)
    (loop for c = (next-char stream)
          do (cond ((char= c #\")
                    (loop-finish))
                   ((char= c #\\)
                    (let ((escaped (next-char stream)))
                      (case escaped
                        ((#\" #\\ #\/) (write-char escaped out))
                        (#\b (write-char #\backspace out))
                        (#\f (write-char #\page out))
                        (#\n (write-char #\lf out))
                        ;; \r は以前から捨てている(改行を LF にそろえる)。
                        (#\r)
                        (#\t (write-char #\tab out))
                        (#\u (write-char (read-unicode-escape stream) out))
                        (t (json-error "Invalid escape \\~a!" escaped)))))
                   (t
                    (write-char c out))))))

(defun read-number (stream)
  (let ((token (with-output-to-string (out)
                 (loop for c = (peek-char nil stream nil nil)
                       for length from 0
                       while (and c (or (digit-char-p c)
                                        (member c '(#\- #\+ #\. #\e #\E))))
                       do (when (>= length *max-number-length*)
                            (json-error "Number is too long!"))
                          (write-char (read-char stream) out)))))
    (parse-number token)))

(defun parse-number (token)
  "-?(0|[1-9][0-9]*)(\\.[0-9]+)?([eE][+-]?[0-9]+)? だけを数値として読む。"
  (let ((position 0)
        (length (length token)))
    (labels ((peek ()
               (when (< position length)
                 (char token position)))
             (invalid ()
               (json-error "Invalid number ~a!" token))
             (digits ()
               ;; 数字の並びを読んで、整数値と桁数を返す。
               (let ((start position))
                 (loop while (and (peek) (digit-char-p (peek)))
                       do (incf position))
                 (when (= start position)
                   (invalid))
                 (values (parse-integer token :start start :end position)
                         (- position start)))))
      (let ((sign (if (eql (peek) #\-)
                      (progn (incf position) -1)
                      1))
            (integer 0)
            (fraction 0)
            (fraction-digits 0)
            (exponent 0)
            (floatp nil))
        (let ((start position))
          (setf integer (digits))
          (when (and (char= (char token start) #\0)
                     (> (- position start) 1))
            (invalid)))
        (when (eql (peek) #\.)
          (incf position)
          (setf floatp t)
          (setf (values fraction fraction-digits) (digits)))
        (when (member (peek) '(#\e #\E))
          (incf position)
          (setf floatp t)
          (let ((exponent-sign (case (peek)
                                 (#\- (incf position) -1)
                                 (#\+ (incf position) 1)
                                 (t 1))))
            (setf exponent (* exponent-sign (digits)))))
        (when (< position length)
          (invalid))
        (if floatp
            (progn
              (when (> (abs exponent) *max-exponent*)
                (json-error "Number ~a is out of range!" token))
              (handler-case
                  (coerce (* sign
                             (+ integer (/ fraction (expt 10 fraction-digits)))
                             (expt 10 exponent))
                          *read-default-float-format*)
                (error ()
                  (json-error "Number ~a is out of range!" token))))
            (* sign integer))))))

(defun read-json (stream)
  "STREAM から JSON の値を 1 つ読む。"
  (read-value stream 0))

(defun read-json-from-string (string)
  (with-input-from-string (stream string)
    (prog1 (read-json stream)
      (skip-whitespace stream)
      (when (peek-char nil stream nil nil)
        (json-error "Unexpected character after JSON!")))))
