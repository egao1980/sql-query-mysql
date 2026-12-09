(defpackage #:sql-query-mysql/tests
  (:use #:cl #:rove #:sql-query #:sql-query-mysql)
  (:shadowing-import-from #:sql-query #:count #:union))

(in-package #:sql-query-mysql/tests)

(defun %sql (stmt &optional (dialect (make-mysql-dialect)))
  (nth-value 0 (compile-sql stmt :dialect dialect)))

(defun %params (stmt &optional (dialect (make-mysql-dialect)))
  (nth-value 1 (compile-sql stmt :dialect dialect)))

(defun %env (name default)
  (let ((v (uiop:getenv name)))
    (if (and v (plusp (length v))) v default)))

(defun %connect ()
  "Live connection (MYSQL_TEST_* env), or NIL."
  (handler-case
      (sql-protocol:connect :driver :mysql
                            :host (%env "MYSQL_TEST_HOST" "127.0.0.1")
                            :port (parse-integer (%env "MYSQL_TEST_PORT" "3306"))
                            :username (%env "MYSQL_TEST_USER" "root")
                            :password (%env "MYSQL_TEST_PASSWORD" "")
                            :database-name (%env "MYSQL_TEST_DATABASE" "cltest")
                            :options '(:connect-timeout 3))
    (sql-protocol:sql-connection-error () nil)))

(defmacro with-live ((var) &body body)
  `(let ((,var (%connect)))
     (if (null ,var)
         (if (uiop:getenv "MYSQL_TEST_REQUIRED")
             (fail "no MySQL server")
             (skip "no MySQL server (MYSQL_TEST_HOST / MYSQL_TEST_PORT)"))
         (unwind-protect (progn ,@body)
           (sql-protocol:disconnect ,var)))))
