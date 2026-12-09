(in-package #:sql-query-mysql)

;;; MySQL vendor AST: INSERT IGNORE, REPLACE INTO, ON DUPLICATE KEY UPDATE.

(defclass insert-ignore-clause (sql-extension sql-clause) ()
  (:documentation "INSERT IGNORE modifier."))

(defclass replace-clause (sql-extension sql-clause) ()
  (:documentation "REPLACE INTO in place of INSERT INTO."))

(defun insert-ignore ()
  "INSERT IGNORE INTO … modifier clause for insert-into."
  (make-instance 'insert-ignore-clause))

(defun replace-into (table &rest clauses)
  "REPLACE INTO TABLE …: delete-then-insert on a duplicate key."
  (apply #'insert-into table (make-instance 'replace-clause) clauses))

(defclass on-duplicate-key-update-clause (sql-extension sql-clause)
  ((set :initarg :set :reader on-duplicate-key-update-set)))

(defclass inserted-value (sql-extension)
  ((column :initarg :column :reader inserted-value-column))
  (:documentation "VALUES(col): the value the INSERT tried to write."))

(defun inserted (column)
  "In ON DUPLICATE KEY UPDATE: the value the INSERT tried to write to COLUMN.
MySQL: the row alias (`new`.`col`, 8.0.19+) for INSERT … VALUES, VALUES(col)
for INSERT … SELECT. MariaDB: VALUES(col)."
  (make-instance 'inserted-value :column column))

(defvar *insert-row-alias* "new"
  "Row alias the MySQL dialect writes after INSERT … VALUES when the statement
has ON DUPLICATE KEY UPDATE.")

(defvar *row-alias-in-scope* nil
  "Bound to the alias name while ON DUPLICATE KEY UPDATE is emitted under one.")

(defun %assignment (a)
  (cond ((typep a 'binary-op) a)
        ((and (consp a) (= 2 (length a))) (:= (first a) (second a)))
        (t (error 'sql-query-error
                  :message (format nil "bad on-duplicate-key-update assignment ~s" a)))))

(defun on-duplicate-key-update (&rest assignments)
  "INSERT … ON DUPLICATE KEY UPDATE col = expr, …. Each assignment is
(:= col expr) or (col expr); use (inserted col) for the new value."
  (when (null assignments)
    (error 'sql-query-error :message "on-duplicate-key-update needs at least one assignment"))
  (make-instance 'on-duplicate-key-update-clause
                 :set (mapcar #'%assignment assignments)))

(defmethod emit-insert-prefix ((dialect mysql-dialect) stmt stream ctx)
  (declare (ignore ctx))
  (let ((clauses (statement-clauses stmt)))
    (cond ((find-if (lambda (c) (typep c 'replace-clause)) clauses)
           (write-string "REPLACE INTO " stream))
          ((find-if (lambda (c) (typep c 'insert-ignore-clause)) clauses)
           (write-string "INSERT IGNORE INTO " stream))
          (t (write-string "INSERT INTO " stream)))))

(defmethod emit-sql ((dialect mysql-dialect) (node inserted-value) stream ctx)
  (declare (ignore ctx))
  (cond (*row-alias-in-scope*
         (emit-ident dialect *row-alias-in-scope* stream)
         (write-char #\. stream)
         (emit-ident dialect (%alias-column (inserted-value-column node)) stream))
        (t
         (write-string "VALUES(" stream)
         (emit-ident dialect (inserted-value-column node) stream)
         (write-char #\) stream))))

(defmethod emit-sql ((dialect mysql-dialect) (clause on-duplicate-key-update-clause) stream ctx)
  (write-string " ON DUPLICATE KEY UPDATE " stream)
  (loop for (a . rest) on (on-duplicate-key-update-set clause)
        do (emit-sql dialect (binary-op-left a) stream ctx)
           (write-string " = " stream)
           (emit-sql dialect (binary-op-right a) stream ctx)
           (when rest (write-string ", " stream))))

(defun %alias-column (column)
  "Column name inside the row alias: <alias>_<col>, so a bare column in the
UPDATE list still means the table's column (equal names are ambiguous, MySQL 1052)."
  (format nil "~a_~a" *row-alias-in-scope*
          (sql-query::ident-string (if (typep column 'column-ref)
                                       (column-ref-name column)
                                       column))))

(defmethod emit-insert-extras ((dialect mysql-dialect) stmt stream ctx)
  (let ((odku (find-if (lambda (c) (typep c 'on-duplicate-key-update-clause))
                       (statement-clauses stmt)))
        (cols (%row-alias-columns dialect stmt)))
    (when odku
      (if cols
          (let ((*row-alias-in-scope* *insert-row-alias*))
            (write-string " AS " stream)
            (emit-ident dialect *row-alias-in-scope* stream)
            (write-char #\( stream)
            (loop for (c . rest) on cols
                  do (emit-ident dialect (%alias-column c) stream)
                     (when rest (write-string ", " stream)))
            (write-char #\) stream)
            (emit-sql dialect odku stream ctx))
          (emit-sql dialect odku stream ctx)))))

(defun %row-alias-columns (dialect stmt)
  "Column list for the row alias, or NIL for VALUES(col): MariaDB (no row alias),
INSERT … SELECT (MySQL refuses one there), or no explicit column list."
  (let ((clauses (statement-clauses stmt)))
    (and (not (typep dialect 'mariadb-dialect))
         (find-if (lambda (c) (typep c 'sql-query::values-clause)) clauses)
         (let ((cols (find-if (lambda (c) (typep c 'sql-query::columns-clause)) clauses)))
           (and cols (sql-query::columns-items cols))))))
