(in-package #:sql-query-mysql/tests)

(deftest registry
  (ok (typep (gethash :mysql *sql-dialect-registry*) 'mysql-dialect))
  (ok (typep (gethash :mariadb *sql-dialect-registry*) 'mariadb-dialect)))

(deftest backtick-quoting-and-params
  (let ((sql (%sql (select (columns :id :|na`me|) (from :users)
                           (where (:= :id (bindparam :id 5)))))))
    (ok (search "SELECT `id`, `na``me` FROM `users` WHERE (`id` = ?)" sql) sql)
    (ok (equalp #(5) (coerce (%params (select (columns :id) (from :t)
                                              (where (:= :id (bindparam :id 5)))))
                             'vector)))))

(deftest limit-offset
  (ok (search "LIMIT 10 OFFSET 20" (%sql (select (columns :id) (from :t) (limit 10) (offset 20)))))
  (ok (search "LIMIT 18446744073709551615 OFFSET 5"
              (%sql (select (columns :id) (from :t) (offset 5))))))

(deftest-parametrize string-literals
    ((value expected)
     ("plain" "'plain'")
     ("it's" "'it''s'")
     ("back\\slash" "_utf8mb4 X'6261636B5C736C617368'"))
  (ok (search expected (%sql (select (columns (lit value)))))))

(deftest returning-refused-mysql-allowed-mariadb
  (let ((stmt (insert-into :t (columns :a) (sql-values 1) (returning :id))))
    (ok (signals (%sql stmt) 'sql-dialect-unsupported))
    (ok (search "RETURNING `id`" (%sql stmt (make-mariadb-dialect))))))

(deftest on-duplicate-key-update-sql
  (let ((sql (%sql (insert-into :t (columns :a :b) (sql-values 1 2)
                                (on-duplicate-key-update (list :b (inserted :b))
                                                         (:= :a 9))))))
    (ok (search "INSERT INTO `t` (`a`, `b`) VALUES (1, 2) AS `new`(`new_a`, `new_b`) ON DUPLICATE KEY UPDATE `b` = `new`.`new_b`, `a` = 9"
                sql)
        sql)))

(deftest on-duplicate-key-update-mariadb-and-select
  ;; MariaDB has no row alias; MySQL refuses one on INSERT … SELECT
  (let ((upsert (insert-into :t (columns :a :b) (sql-values 1 2)
                             (on-duplicate-key-update (list :b (inserted :b))))))
    (ok (search "VALUES (1, 2) ON DUPLICATE KEY UPDATE `b` = VALUES(`b`)"
                (%sql upsert (make-mariadb-dialect)))))
  (let ((sql (%sql (insert-into :t (columns :a :b)
                                (select (columns :x :y) (from :s))
                                (on-duplicate-key-update (list :b (inserted :b)))))))
    (ok (search "ON DUPLICATE KEY UPDATE `b` = VALUES(`b`)" sql) sql)
    (ok (not (search " AS `new`" sql)) sql)))

(deftest insert-ignore-and-replace
  (ok (search "INSERT IGNORE INTO `t`" (%sql (insert-into :t (insert-ignore) (columns :a) (sql-values 1)))))
  (ok (search "REPLACE INTO `t`" (%sql (replace-into :t (columns :a) (sql-values 1))))))

(deftest ddl-types
  (let* ((d (make-mysql-dialect))
         (sql (%sql (create-table :users
                      (column :id :type :integer :primary-key t :autoincrement t)
                      (column :name :type '(:varchar 100) :not-null t)
                      (column :amount :type '(:decimal 12 2))
                      (column :meta :type :json)
                      (column :at :type :timestamptz)
                      (column :raw :type :blob))
                    d)))
    (dolist (frag '("`id` INT AUTO_INCREMENT PRIMARY KEY" "VARCHAR(100) NOT NULL"
                    "DECIMAL(12,2)" "`meta` JSON" "TIMESTAMP(6)" "LONGBLOB"))
      (ok (search frag sql) frag))
    (ok (string= "DATETIME(6)" (dialect-type-sql d :timestamp)))
    (ok (string= "BOOLEAN" (dialect-type-sql d :boolean)))))

(deftest unsupported-features
  (let ((d (make-mysql-dialect)))
    (ok (signals (%sql (create-type :euros :as :numeric) d) 'sql-dialect-unsupported))
    (ok (signals (%sql (create-domain :posint :as :integer) d) 'sql-dialect-unsupported))
    (ok (signals (%sql (select (distinct :a) (columns :a) (from :t)) d)
                 'sql-dialect-unsupported))))

(deftest functions
  (let ((sql (%sql (select (columns (json-unquote (json-extract :doc "$.a")) (now) (last-insert-id))))))
    (ok (search "JSON_UNQUOTE(JSON_EXTRACT(`doc`, '$.a'))" sql) sql)
    (ok (search "NOW()" sql))
    (ok (search "LAST_INSERT_ID()" sql))))

;;; Live (skipped without a server)

(deftest live-roundtrip
  (with-live (c)
    (let ((d (dialect-for-connection c)))
      ;; mariadb-dialect on MariaDB (sql-backend-mysql 0.2.0), mysql-dialect on MySQL
      (ok (typep d 'mysql-dialect))
      (execute-query c (drop-table :sqm_users :if-exists t) :dialect d)
      (execute-query c (create-table :sqm_users
                         (column :id :type :integer :primary-key t :autoincrement t)
                         (column :name :type '(:varchar 50) :not-null t :unique t)
                         (column :visits :type :integer :default 0))
                     :dialect d)
      (execute-query c (insert-into :sqm_users (columns :name) (sql-values "ada")) :dialect d)
      (ok (= 1 (sql-backend-mysql:last-insert-id c)))
      (execute-query c (insert-into :sqm_users (columns :name) (sql-values "back\\slash 'q'"))
                     :dialect d)
      (execute-query c (insert-into :sqm_users (columns :name :visits) (sql-values "ada" 1)
                                    (on-duplicate-key-update
                                     (list :visits (:+ :visits (inserted :visits)))))
                     :dialect d)
      (let ((rows (fetch-all-query c (select (columns :name :visits) (from :sqm_users)
                                             (order-by :id) (limit 5))
                                   :dialect d)))
        (ok (equal '((:name "ada" :visits 1) (:name "back\\slash 'q'" :visits 0)) rows)
            (prin1-to-string rows)))
      (execute-query c (drop-table :sqm_users) :dialect d))))
