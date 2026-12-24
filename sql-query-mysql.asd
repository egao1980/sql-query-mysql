(defsystem "sql-query-mysql"
  :version "0.3.0"
  :description "sql-query dialect backend — MySQL / MariaDB"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ((:version "sql-query" "0.4.0") (:version "encoding-protocol" "0.3.0")
               (:version "json-protocol" "0.3.0"))
  :serial t
  :pathname "src"
  :components ((:file "package")
               (:file "extensions")
               (:file "dialect")
               (:file "vendor"))
  :in-order-to ((test-op (test-op "sql-query-mysql/tests"))))

(defsystem "sql-query-mysql/tests"
  :depends-on ("sql-query-mysql" (:version "sql-backend-mysql" "0.2.0") "json-backend-jzon"
               (:version "rove" "0.15.1") (:version "rove-fixtures" "0.1.2"))
  :pathname "tests"
  :serial t
  :components ((:file "package")
               (:file "mysql-test")
               (:file "safety-test"))
  :perform (test-op (o c)
             (unless (symbol-call :rove :run c)
               (error "tests failed for ~A" (component-name c)))))
