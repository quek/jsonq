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

(define-condition json-reader-error (simple-error)
  ())

(define-condition json-invalid-token-error (json-reader-error)
  ())

(defun json-error (control &rest args)
  (error 'json-reader-error :format-control control :format-arguments args))

(defun invalid-token (token)
  (error 'json-invalid-token-error
         :format-control "Invalid token ~a!" :format-arguments (list token)))

(defun ascii-digit-p (char)
  "0 から 9 なら真。digit-char-p は全角の数字なども数字とみなすので使わない。"
  (char<= #\0 char #\9))

(defun skip-whitespace (stream)
  (loop while (member (peek-char nil stream nil nil) '(#\space #\tab #\lf #\cr))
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
          ((or (char= c #\-) (ascii-digit-p c))
           (read-number stream))
          ((char<= #\a c #\z)
           (read-literal stream))
          (t
           (invalid-token c)))))

(defun read-literal (stream)
  (let ((token (with-output-to-string (out)
                 (loop for c = (peek-char nil stream nil nil)
                       for length from 0
                       while (and c (char<= #\a c #\z) (< length 6))
                       do (write-char (read-char stream) out)))))
    (cond ((string= token "true") t)
          ((string= token "false") nil)
          ((string= token "null") nil)
          (t (invalid-token token)))))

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
        do (let ((c (next-char stream)))
             (setf code (+ (* code 16)
                           (or (and (< (char-code c) 128) (digit-char-p c 16))
                               (json-error "Invalid \\u escape!")))))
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
                       while (and c (or (ascii-digit-p c)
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
             (skip (char)
               (when (eql (peek) char)
                 (incf position)))
             (invalid ()
               (json-error "Invalid number ~a!" token))
             (out-of-range ()
               (json-error "Number ~a is out of range!" token))
             (digits ()
               ;; 数字の並びを読んで、整数値と桁数を返す。
               (let ((start position))
                 (loop while (and (peek) (ascii-digit-p (peek)))
                       do (incf position))
                 (when (= start position)
                   (invalid))
                 (values (parse-integer token :start start :end position)
                         (- position start)))))
      (let* ((sign (if (skip #\-) -1 1))
             (start position)
             (integer (digits))
             (fraction 0)
             (fraction-digits 0)
             (exponent 0)
             (floatp nil))
        (when (and (char= (char token start) #\0)
                   (> (- position start) 1))
          (invalid))
        (when (skip #\.)
          (setf floatp t
                (values fraction fraction-digits) (digits)))
        (when (or (skip #\e) (skip #\E))
          (setf floatp t
                exponent (* (cond ((skip #\-) -1)
                                  (t (skip #\+) 1))
                            (digits))))
        (when (< position length)
          (invalid))
        (cond ((not floatp)
               (* sign integer))
              ((> (abs exponent) *max-exponent*)
               (out-of-range))
              (t
               (handler-case
                   (coerce (* sign
                              (+ integer (/ fraction (expt 10 fraction-digits)))
                              (expt 10 exponent))
                           *read-default-float-format*)
                 (error ()
                   (out-of-range)))))))))

(defun read-json (stream)
  "STREAM から JSON の値を 1 つ読む。"
  (read-value stream 0))

(defun read-json-from-string (string)
  (with-input-from-string (stream string)
    (prog1 (read-json stream)
      (skip-whitespace stream)
      (when (peek-char nil stream nil nil)
        (json-error "Unexpected character after JSON!")))))
