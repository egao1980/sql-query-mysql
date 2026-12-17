# sql-query-mysql

[sql-query](https://github.com/egao1980/sql-query) dialect for MySQL 8+ and MariaDB. Runs over `sql-backend-mysql` ([sql-protocol](https://github.com/egao1980/sql-protocol)), the pure-Lisp [mysql-protocol](https://github.com/egao1980/mysql-protocol) client.

| | |
|--|--|
| identifiers | backticks (`` `na``me` ``) |
| parameters | `?` |
| strings | `'…'` with `'` doubled; a string with a backslash is sent as `_utf8mb4 X'…'` (same result with or without `NO_BACKSLASH_ESCAPES`) |
| paging | `LIMIT n OFFSET m` (`OFFSET` alone → `LIMIT 18446744073709551615 OFFSET m`) |
| upsert | `(on-duplicate-key-update (list :b (inserted :b)))` → MySQL: `VALUES (…) AS new(new_a, new_b) ON DUPLICATE KEY UPDATE b = new.new_b` (row alias, 8.0.19+; `VALUES(b)` on INSERT … SELECT); MariaDB dialect: `VALUES(b)`. A MariaDB server gets the MariaDB dialect automatically (sql-backend-mysql 0.2.0); `insert-ignore`, `replace-into` |
| generated ids | no `RETURNING` on MySQL (signals `sql-dialect-unsupported`): use `sql-backend-mysql:last-insert-id` or the INSERT result's `result-last-insert-id`. `mariadb-dialect` (`:mariadb`) emits `RETURNING` (MariaDB 10.5+, INSERT / DELETE) |
| DDL | `:integer` INT, `:string` VARCHAR(255), `(:varchar n)`, `(:decimal p s)`, `:numeric` DECIMAL(65,30), `:boolean` BOOLEAN, `:double` DOUBLE, `:blob` LONGBLOB, `:timestamp` DATETIME(6), `:timestamptz` TIMESTAMP(6), `:time` TIME(6), `:json` JSON, `:uuid` CHAR(36); auto-increment PK → `INT AUTO_INCREMENT PRIMARY KEY` |
| JSON | `:json` / `:jsonb` values encode through json-protocol (bind a backend, e.g. json-backend-jzon): `(typed '(1 2) :json)` → `CAST('[1,2]' AS JSON)`; a string is taken as JSON text |
| ALTER TABLE | several actions are one statement: `ALTER TABLE t ADD COLUMN a INT, ADD COLUMN b INT` |
| locks | `FOR UPDATE` / `FOR SHARE` [`OF` …] [`NOWAIT` / `SKIP LOCKED`] |
| procedures | `CREATE PROCEDURE … BEGIN …; END` (statement bodies), `CALL` |
| unsupported (signals) | `RETURNING` (MySQL), `FULL OUTER JOIN`, `DISTINCT ON`, `CREATE TYPE` / domains, `LOCK TABLE`, `FOR NO KEY UPDATE` / `KEY SHARE` |

Functions: `json-extract`, `json-unquote`, `json-object`, `json-array`, `json-set`, `date-format`, `now`, `last-insert-id`, `group-concat`, plus registered `sql-func` names (`:concat`, `:ifnull`, `:date-add`, `:unix-timestamp`, `:json-contains`, …). Operators `->`, `->>`, `DIV`, `REGEXP`, `<=>`, bit ops.

```lisp
(asdf:load-system "sql-query-mysql")
(asdf:load-system "sql-backend-mysql")

(sql-protocol:with-connection (c :driver :mysql :database-name "app" :username "app" :password "…")
  (sql-query:execute-query
   c (sql-query:insert-into :counters (sql-query:columns :name :n) (sql-query:sql-values "hits" 1)
       (sql-query-mysql:on-duplicate-key-update
        (list :n (sql-query:ensure-expr '(:+ :n 1)))))))
```

`dialect-for-connection` picks the dialect from the connection's driver keyword (`:mysql`).

## Tests

```sh
cl-repo test                                         # SQL text; live round trip skips
MYSQL_TEST_PORT=3306 MYSQL_TEST_PASSWORD=… cl-repo test
```

## License

MIT
