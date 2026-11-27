(in-package :jsonq.test)

(fiasco:deftest basic-test ()
  (fiasco:is (string= (princ-to-string (jsonq:obj))
                      "{}"))
  (fiasco:is (string= (princ-to-string (jsonq:obj :a "b"))
                      "{\"a\": \"b\"}"))
  (fiasco:is (string= (princ-to-string (jsonq:obj :a "b" :cc-cc "d" "ee-ee" "f"))
                      "{\"a\": \"b\", \"ccCc\": \"d\", \"ee-ee\": \"f\"}"))
  (fiasco:is (string= (princ-to-string (jsonq:obj :a 1 :b 2 :a 10))
                      "{\"a\": 10, \"b\": 2}"))
  (fiasco:is (string= (princ-to-string (jsonq:obj :a 1 :b 2 * (jsonq:obj :a 10 :c 3)))
                      "{\"a\": 10, \"b\": 2, \"c\": 3}")))

(defclass a ()
  ((s1 :initarg :s1 :initform 1 :reader s1-of)
   (s2 :initform 2)))

(fiasco:deftest slot-test ()
  (let ((a (make-instance 'a)))
    (fiasco:is (string= (princ-to-string (jsonq:to-json a))
                        "{\"s1\": 1, \"s2\": 2}"))
    (fiasco:is (string= (princ-to-string (jsonq:to-json a :slots '(s2)))
                        "{\"s2\": 2}"))
    (fiasco:is (string= (princ-to-string (jsonq:to-json a :slots `((s1 s1-of))))
                        "{\"s1\": 1}"))
    (fiasco:is (string= (princ-to-string (jsonq:to-json (make-instance 'a :s1 '("a" "b"))))
                        "{\"s1\": [\"a\", \"b\"], \"s2\": 2}"))))

(fiasco:deftest arr-test ()
  (fiasco:is (string= (princ-to-string (jsonq:arr (list 1 2 3)))
                      "[1, 2, 3]")))

(fiasco:deftest q-test ()
  (let ((json (jsonq:obj :a (jsonq:arr (list 11 22 33)) :b "bb")))
    (fiasco:is (string= "bb" (jsonq:q json :b)))
    (fiasco:is (= 22 (jsonq:q json :a 1)))))

(fiasco:deftest read-test ()
  (fiasco:is (string= (format nil "a~cb" #\lf)
                      (jsonq:read-json-from-string "\"a\\nb\""))))

(defun read-to-string (string)
  (princ-to-string (jsonq:read-json-from-string string)))

(fiasco:deftest read-value-test ()
  (fiasco:is (string= "{}" (read-to-string "{}")))
  (fiasco:is (string= "[]" (read-to-string " [ ] ")))
  (fiasco:is (string= "{\"a\": 1, \"b\": [true, null, null, \"c\"], \"d\": {\"e\": -2}}"
                      (read-to-string
                       "{\"a\":1,\"b\":[true,false,null,\"c\"],\"d\":{\"e\":-2}}")))
  (fiasco:is (eq t (jsonq:read-json-from-string "true")))
  (fiasco:is (eq nil (jsonq:read-json-from-string "false")))
  (fiasco:is (eq nil (jsonq:read-json-from-string "null")))
  ;; 同じキーは最初の位置のまま後の値になる
  (fiasco:is (string= "{\"a\": 2, \"b\": 3}"
                      (read-to-string "{\"a\":1,\"b\":3,\"a\":2}")))
  (let ((json (jsonq:read-json-from-string "{\"a\": [11, 22], \"b\": \"bb\"}")))
    (fiasco:is (= 22 (jsonq:q json "a" 1)))
    (fiasco:is (string= "bb" (jsonq:q json :b)))
    (fiasco:is (equal "bb" (cdr (assoc "b" (jsonq:lisp json) :test #'equal))))))

(fiasco:deftest read-number-test ()
  (fiasco:is (eql 0 (jsonq:read-json-from-string "0")))
  (fiasco:is (eql -12 (jsonq:read-json-from-string "-12")))
  (fiasco:is (eql 123456789012345678901234567890
                  (jsonq:read-json-from-string "123456789012345678901234567890")))
  (fiasco:is (eql 1.5 (jsonq:read-json-from-string "1.5")))
  (fiasco:is (eql -0.25 (jsonq:read-json-from-string "-0.25")))
  (fiasco:is (eql 1000.0 (jsonq:read-json-from-string "1e3")))
  (fiasco:is (eql 0.0015 (jsonq:read-json-from-string "1.5E-3")))
  (fiasco:is (eql 1.5d0 (let ((*read-default-float-format* 'double-float))
                          (jsonq:read-json-from-string "1.5"))))
  (dolist (invalid '("+1" "01" "1." ".5" "-" "1e" "1/2" "1d0" "0x10" "--1"
                     "1e99999" "1e9999999999999999999"
                     ;; 全角の数字は数値にしない
                     "１" "1２" "[1２]" "1.５" "1e５"))
    (fiasco:signals jsonq::json-reader-error
      (jsonq:read-json-from-string invalid)))
  (fiasco:signals jsonq::json-reader-error
    (jsonq:read-json-from-string (make-string 1000 :initial-element #\9))))

(fiasco:deftest read-string-test ()
  (fiasco:is (string= (format nil "a\"b\\c/d~ce~cf" #\tab #\lf)
                      (jsonq:read-json-from-string "\"a\\\"b\\\\c\\/d\\te\\nf\"")))
  ;; \r は捨てる
  (fiasco:is (string= (format nil "a~cb" #\lf)
                      (jsonq:read-json-from-string "\"a\\r\\nb\"")))
  (fiasco:is (string= "あ" (jsonq:read-json-from-string "\"\\u3042\"")))
  (fiasco:is (string= (string (code-char #x1F600))
                      (jsonq:read-json-from-string "\"\\uD83D\\uDE00\"")))
  (fiasco:is (string= "a:b,c{d}[e]#p"
                      (jsonq:read-json-from-string "\"a:b,c{d}[e]#p\"")))
  (dolist (invalid '("\"a" "\"\\x\"" "\"\\u12\"" "\"\\uD83D\"" "\"\\uDE00\""
                     "\"\\u３０４２\""))
    (fiasco:signals jsonq::json-reader-error
      (jsonq:read-json-from-string invalid))))

(fiasco:deftest read-invalid-test ()
  (dolist (invalid '("" " " "{" "[" "[1," "[1 2]" "[1,]" "{\"a\"}" "{\"a\":}"
                     "{\"a\":1,}" "{a:1}" "{1:2}" "True" "nil" "t" "[foo]"
                     "{} {}" "1 2" "[1]]"))
    (fiasco:signals jsonq::json-reader-error
      (jsonq:read-json-from-string invalid))))

(fiasco:deftest read-lisp-syntax-test ()
  ;; Lisp の reader の構文は読まない
  (dolist (invalid '("{\"a\": #1=(1 . #1#)}"
                     "[#p\"/etc/passwd\"]"
                     "[#(1 2 3)]"
                     "[#1000000*1]"
                     "[#.(+ 1 2)]"
                     "[(1 2)]"
                     "['a]"
                     "[cl-user::foo]"
                     "[|foo|]"
                     "[#\\a]"
                     "[1 ; comment
]"))
    (fiasco:signals jsonq::json-reader-error
      (jsonq:read-json-from-string invalid)))
  ;; 読めなかったトークンをシンボルとして残さない
  (fiasco:signals jsonq::json-reader-error
    (jsonq:read-json-from-string "[jsonq-read-lisp-syntax-test-token]"))
  (fiasco:is (null (find-symbol "JSONQ-READ-LISP-SYNTAX-TEST-TOKEN" :jsonq))))

(fiasco:deftest read-depth-test ()
  (flet ((nested (depth)
           (concatenate 'string
                        (make-string depth :initial-element #\[)
                        (make-string depth :initial-element #\]))))
    (fiasco:is (jsonq:read-json-from-string (nested 100)))
    (fiasco:signals jsonq::json-reader-error
      (jsonq:read-json-from-string (nested 1000)))
    (fiasco:signals jsonq::json-reader-error
      (jsonq:read-json-from-string (make-string 1000000 :initial-element #\[)))))

(run-package-tests :interactive t)
