(defpackage #:sql-query-mysql
  (:use #:cl #:sql-query)
  (:shadowing-import-from #:sql-query #:count #:union)
  (:export #:mysql-dialect
           #:mariadb-dialect
           #:make-mysql-dialect
           #:make-mariadb-dialect
           #:use-mysql-dialect
           #:register-mysql-extensions
           ;; helpers
           #:json-extract #:json-unquote #:json-object #:json-array #:json-set
           #:date-format #:now #:last-insert-id #:group-concat #:inserted
           ;; vendor SQL
           #:on-duplicate-key-update #:on-duplicate-key-update-clause
           #:insert-ignore #:insert-ignore-clause #:replace-into
           #:register-mysql-vendor-extensions))

(in-package #:sql-query-mysql)
