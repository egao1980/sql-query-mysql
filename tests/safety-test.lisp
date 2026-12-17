(in-package #:sql-query-mysql/tests)

;;; Review 2026-12-17 (sql-query-mysql #3, sql-query #24-#27): JSON through
;;; json-protocol, no other system's internals, quoting that no identifier or
;;; value can break, one statement per ALTER TABLE.

(defparameter *quoting-vectors*
  (uiop:read-file-form
   (asdf:system-relative-pathname "sql-query-mysql" "tests/fixtures/quoting-vectors.sexp"))
  "(:text :ident) from SQLAlchemy 2.0's MySQL dialect (quoting-vectors.py).")

(defun %hex-decode (sql)
  "Text of a _utf8mb4 X'..' literal in SQL."
  (let* ((start (+ (search "X'" sql) 2))
         (end (position #\' sql :start start))
         (hex (subseq sql start end))
         (octets (make-array (/ (length hex) 2) :element-type '(unsigned-byte 8))))
    (dotimes (i (length octets))
      (setf (aref octets i) (parse-integer hex :start (* 2 i) :end (+ 2 (* 2 i)) :radix 16)))
    (encoding-protocol:decode octets :encoding :utf-8)))

(defun %ansi-quote (text)
  (with-output-to-string (s)
    (write-char #\' s)
    (loop for c across text do (when (char= c #\') (write-char #\' s)) (write-char c s))
    (write-char #\' s)))

(deftest identifiers-match-reference
  (ok (<= 10 (length *quoting-vectors*)))
  (dolist (d (list (make-mysql-dialect) (make-mariadb-dialect)))
    (dolist (v *quoting-vectors*)
      (let ((q (getf v :ident)))
        (ok (equal (format nil "SELECT ~a FROM ~a" q q)
                   (%sql (select (columns (col (getf v :text))) (from (getf v :text))) d))
            (format nil "identifier ~s" (getf v :text)))))))

(deftest string-literals-hold-with-and-without-backslash-escapes
  ;; A backslash only means something in the default sql_mode; a hex literal
  ;; reads the same under NO_BACKSLASH_ESCAPES. Without a backslash, ' doubled
  ;; is the same text in both modes.
  (dolist (v *quoting-vectors*)
    (let* ((text (getf v :text))
           (sql (%sql (select (columns (lit text)))))
           (literal (subseq sql (length "SELECT "))))
      (if (find #\\ text)
          (progn
            (ok (string= "_utf8mb4 X'" literal :end2 (min 11 (length literal)))
                (format nil "hex literal for ~s" text))
            (ok (notany (lambda (c) (member c '(#\\ #\" #\`))) (subseq literal 11)))
            (ok (equal text (%hex-decode literal))))
          (ok (equal (%ansi-quote text) literal) (format nil "literal ~s" text))))))

(deftest values-bind-as-parameters
  (dolist (v *quoting-vectors*)
    (multiple-value-bind (sql params)
        (compile-sql (select (columns :a) (from :t) (where (:= :a (bindparam :v (getf v :text)))))
                     :dialect (make-mysql-dialect))
      (ok (equal "SELECT `a` FROM `t` WHERE (`a` = ?)" sql))
      (ok (equal (list (getf v :text)) params)))))

(deftest nul-refused
  (let ((nul (format nil "a~cb" (code-char 0))))
    (ok (signals (%sql (select (from nul))) 'sql-query-error))
    (ok (signals (%sql (select (columns (lit nul)))) 'sql-query-error))
    (ok (signals (%sql (select (columns (lit (format nil "a\\~cb" (code-char 0)))))) 'sql-query-error)
        "NUL next to a backslash too")))

(deftest json-type-writes-json-text
  (let ((d (make-mysql-dialect)))
    (ok (equal "SELECT CAST('[1,2]' AS JSON)" (%sql (select (columns (typed '(1 2) :json))) d)))
    (ok (string= "[1,2,3]" (encode-sql-value d :json '(1 2 3))))
    (ok (string= "{\"a\":1}" (encode-sql-value d :json '(("a" . 1)))))
    (ok (string= "{\"ok\":true}" (encode-sql-value d :json "{\"ok\":true}"))
        "a string is JSON text already")
    (ok (equal '("[1,2]")
               (%params (insert-into :t (columns :doc)
                                     (sql-values (bindparam :d '(1 2) :type :json))))))))

(deftest alter-table-several-actions-one-statement
  (dolist (d (list (make-mysql-dialect) (make-mariadb-dialect)))
    (ok (equal "ALTER TABLE `t` ADD COLUMN `a` INT, ADD COLUMN `b` INT"
               (%sql (alter-table :t (add-column :a :type :integer) (add-column :b :type :integer))
                     d)))))

(deftest delete-returning
  (let ((stmt (delete-from :t (where (:= :id 1)) (returning :id))))
    (ok (signals (%sql stmt) 'sql-dialect-unsupported) "MySQL has no RETURNING")
    (ok (equal "DELETE FROM `t` WHERE (`id` = 1) RETURNING `id`"
               (%sql stmt (make-mariadb-dialect))))))

(deftest no-internal-symbols-of-other-systems
  (let ((files (uiop:directory-files
                (asdf:system-relative-pathname "sql-query-mysql" "src/") "*.lisp")))
    (ok (<= 4 (length files)) "src files found")
    (dolist (file files)
      (let ((text (uiop:read-file-string file)))
        (ok (null (search "::" text)) (format nil "no pkg::name in ~a" (file-namestring file)))))))
