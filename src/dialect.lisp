(in-package #:sql-query-mysql)

(defclass mysql-dialect (ansi-dialect) ()
  (:documentation "MySQL 8+: backtick identifiers, ? params, LIMIT / OFFSET,
AUTO_INCREMENT, no RETURNING (read LAST_INSERT_ID()), ON DUPLICATE KEY UPDATE."))

(defclass mariadb-dialect (mysql-dialect) ()
  (:documentation "MariaDB 10.5+: the MySQL dialect plus INSERT / DELETE … RETURNING."))

(defun make-mysql-dialect () (make-instance 'mysql-dialect))
(defun make-mariadb-dialect () (make-instance 'mariadb-dialect))

(defmethod dialect-param-style ((dialect mysql-dialect)) :question)
(defmethod dialect-quote-char ((dialect mysql-dialect)) #\`)

(defmethod dialect-combines-alter-actions-p ((dialect mysql-dialect))
  "ALTER TABLE t ADD COLUMN a INT, ADD COLUMN b INT: one statement."
  t)

(defmethod emit-string-literal ((dialect mysql-dialect) string stream)
  "'…' with ' doubled. A string holding a backslash goes out as
_utf8mb4 X'…', which reads the same with or without NO_BACKSLASH_ESCAPES."
  (if (find #\\ string)
      (format stream "_utf8mb4 X'~{~2,'0X~}'"
              (coerce (encoding-protocol:encode string :encoding :utf-8) 'list))
      (call-next-method)))

(defmethod dialect-type-sql ((dialect mysql-dialect) type-spec)
  (cond
    ((null type-spec) "TEXT")
    ((stringp type-spec) type-spec)
    ((keywordp type-spec)
     (case type-spec
       ((:integer :int) "INT")
       ((:bigint) "BIGINT")
       ((:smallint) "SMALLINT")
       ((:text :clob) "TEXT")
       ((:string :varchar) "VARCHAR(255)")
       ((:char :character) "CHAR(1)")
       ((:boolean :bool) "BOOLEAN")
       ((:real :float) "FLOAT")
       ((:double :double-precision) "DOUBLE")
       ((:numeric :decimal) "DECIMAL(65,30)")
       ((:blob :binary :bytea) "LONGBLOB")
       ((:timestamp :datetime) "DATETIME(6)")
       ((:timestamptz) "TIMESTAMP(6)")
       ((:time) "TIME(6)")
       ((:date) "DATE")
       ((:json :jsonb) "JSON")
       ((:uuid) "CHAR(36)")
       ((:serial) "INT AUTO_INCREMENT")
       (otherwise (call-next-method))))
    ((and (consp type-spec) (eq (first type-spec) :varchar))
     (format nil "VARCHAR(~a)" (second type-spec)))
    ((and (consp type-spec) (member (first type-spec) '(:char :character)))
     (format nil "CHAR(~a)" (second type-spec)))
    ((and (consp type-spec) (member (first type-spec) '(:numeric :decimal)))
     (format nil "DECIMAL(~{~a~^,~})" (rest type-spec)))
    ((and (consp type-spec) (member (first type-spec) '(:varbinary :binary)))
     (format nil "~a(~a)" (if (eq (first type-spec) :binary) "BINARY" "VARBINARY")
             (second type-spec)))
    (t (call-next-method))))

(defmethod dialect-autoincrement-pk ((dialect mysql-dialect))
  "INT AUTO_INCREMENT PRIMARY KEY")

(defmethod dialect-autoincrement-suffix ((dialect mysql-dialect))
  " AUTO_INCREMENT")

(defmethod emit-limit-offset ((dialect mysql-dialect) lim off stream ctx)
  ;; MySQL has no OFFSET without LIMIT: use the documented max row count.
  (when (or lim off)
    (write-string " LIMIT " stream)
    (if lim
        (emit-sql dialect (lit (limit-count lim)) stream ctx)
        (write-string "18446744073709551615" stream)))
  (when off
    (write-string " OFFSET " stream)
    (emit-sql dialect (lit (offset-count off)) stream ctx)))

(defun %unsupported (dialect feature message)
  (error 'sql-dialect-unsupported :feature feature :dialect dialect :message message))

(defmethod emit-returning ((dialect mysql-dialect) items stream ctx)
  (declare (ignore items stream ctx))
  (%unsupported dialect :returning
                "MySQL has no RETURNING: run the INSERT, then SELECT LAST_INSERT_ID()
(sql-query-mysql:last-insert-id), or use mariadb-dialect"))

(defmethod emit-returning ((dialect mariadb-dialect) items stream ctx)
  (write-string " RETURNING " stream)
  (emit-column-list dialect items stream ctx))

(defmethod emit-for-update ((dialect mysql-dialect) clause stream ctx)
  (write-string (ecase (or (for-update-strength clause) :update)
                  (:update " FOR UPDATE")
                  (:share " FOR SHARE")
                  ((:no-key-update :key-share)
                   (%unsupported dialect (for-update-strength clause)
                                 "MySQL locks rows FOR UPDATE or FOR SHARE only")))
                stream)
  (when (for-update-of clause)
    (write-string " OF " stream)
    (emit-column-list dialect (for-update-of clause) stream ctx))
  (when (for-update-nowait clause) (write-string " NOWAIT" stream))
  (when (for-update-skip-locked clause) (write-string " SKIP LOCKED" stream)))

(defmethod join-type-sql ((dialect mysql-dialect) type)
  (if (eq type :full)
      (%unsupported dialect :full-join "MySQL has no FULL OUTER JOIN")
      (call-next-method)))

(defmethod emit-create-procedure ((dialect mysql-dialect) stmt stream ctx)
  "CREATE PROCEDURE name(IN a INT, …) BEGIN stmt; … END (statement bodies)."
  (when (create-procedure-or-replace stmt)
    (%unsupported dialect :create-or-replace-procedure
                  "MySQL has no CREATE OR REPLACE PROCEDURE (DROP it first)"))
  (write-string "CREATE PROCEDURE " stream)
  (emit-ident dialect (create-procedure-name stmt) stream)
  (write-char #\( stream)
  (loop for (p . rest) on (create-procedure-params stmt)
        do (write-string (ecase (procedure-param-mode p)
                           (:in "IN ") (:out "OUT ") (:inout "INOUT "))
                         stream)
           (emit-ident dialect (procedure-param-name p) stream)
           (write-char #\Space stream)
           (write-string (dialect-type-sql dialect (procedure-param-type p)) stream)
           (when rest (write-string ", " stream)))
  (write-string ") BEGIN " stream)
  (dolist (form (create-procedure-body stmt))
    (emit-sql dialect form stream ctx)
    (write-string "; " stream))
  (write-string "END" stream))

(defmethod emit-call ((dialect mysql-dialect) stmt stream ctx)
  (write-string "CALL " stream)
  (emit-ident dialect (call-name stmt) stream)
  (write-char #\( stream)
  (loop for (arg . rest) on (call-args stmt)
        do (emit-sql dialect (if (typep arg 'binary-op) (binary-op-right arg) (ensure-expr arg))
                     stream ctx)
           (when rest (write-string ", " stream)))
  (write-char #\) stream))

(macrolet ((reject (class feature message)
             `(defmethod emit-sql ((dialect mysql-dialect) (stmt ,class) stream ctx)
                (declare (ignore stmt stream ctx))
                (%unsupported dialect ,feature ,message))))
  (reject drop-type-statement :drop-type "MySQL has no DROP TYPE")
  (reject alter-type-statement :alter-type "MySQL has no ALTER TYPE")
  (reject create-domain-statement :create-domain "MySQL has no CREATE DOMAIN")
  (reject drop-domain-statement :drop-domain "MySQL has no DROP DOMAIN"))

(defmethod emit-create-type ((dialect mysql-dialect) stmt stream ctx)
  (declare (ignore stmt stream ctx))
  (%unsupported dialect :create-type "MySQL has no CREATE TYPE (use ENUM / SET column types)"))

(defmethod emit-lock-table ((dialect mysql-dialect) stmt stream ctx)
  (declare (ignore stmt stream ctx))
  (%unsupported dialect :lock-table "MySQL uses LOCK TABLES … READ|WRITE; use a raw fragment"))

(defmethod initialize-instance :after ((dialect mysql-dialect) &key)
  (register-mysql-extensions dialect))

(defun use-mysql-dialect ()
  "Register :mysql and :mariadb dialects (does not take *SQL-DIALECT* unless unset)."
  (let ((d (make-mysql-dialect)))
    (register-sql-dialect :mysql d)
    (register-sql-dialect :mariadb (make-mariadb-dialect))
    (unless *sql-dialect* (setf *sql-dialect* d))
    d))

(use-mysql-dialect)
