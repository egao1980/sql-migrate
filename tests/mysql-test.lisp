(in-package #:sql-migrate/tests)

;;; MySQL / MariaDB live (sql-migrate#8): MYSQL_TEST_* env; skipped without a
;;; server unless MYSQL_TEST_REQUIRED. DDL auto-commits: no transaction.

(defun %my-env (name default)
  (let ((v (uiop:getenv name)))
    (if (and v (plusp (length v))) v default)))

(defun %mysql-connect ()
  (handler-case
      (sql-protocol:connect :driver :mysql
                            :host (%my-env "MYSQL_TEST_HOST" "127.0.0.1")
                            :port (parse-integer (%my-env "MYSQL_TEST_PORT" "3306"))
                            :username (%my-env "MYSQL_TEST_USER" "root")
                            :password (%my-env "MYSQL_TEST_PASSWORD" "")
                            :database-name (%my-env "MYSQL_TEST_DATABASE" "cltest")
                            :options '(:connect-timeout 3))
    (sql-protocol:sql-connection-error () nil)))

(defun %mysql-drop (c)
  (dolist (table '("widgets" "sql_migrate_version"))
    (sql-protocol:execute c (format nil "DROP TABLE IF EXISTS ~A" table))))

(deftest mysql-live-upgrade-downgrade
  (let ((c (%mysql-connect)))
    (cond
      ((null c)
       (if (uiop:getenv "MYSQL_TEST_REQUIRED")
           (fail "no MySQL server")
           (skip "no MySQL server (MYSQL_TEST_HOST / MYSQL_TEST_PORT)")))
      (t
       (unwind-protect
            (let ((dir (%dir))
                  (target nil))
              (%mysql-drop c)
              (setf target (make-sql-target c :directory dir))
              (ok (not (rev:target-transactional-p target)) "DDL auto-commits")
              (ok (null (current-revision c dir)))
              (upgrade c dir)
              (ok (equal "0002" (current-revision c dir)))
              (sql-protocol:execute c "INSERT INTO widgets (name, color) VALUES (?, ?)"
                                    '("w" "red"))
              (ok (equal "red" (getf (sql-protocol:fetch
                                      (sql-protocol:execute c "SELECT color FROM widgets"))
                                     :color)))
              (ok (null (rev:target-drift target dir)) "reflected schema = head")
              (downgrade c dir :count 1)
              (ok (equal "0001" (current-revision c dir)))
              (ok (signals (sql-protocol:execute c "SELECT color FROM widgets") 'error))
              (downgrade c dir :target :base)
              (ok (null (current-revision c dir))))
         (ignore-errors (%mysql-drop c))
         (sql-protocol:disconnect c))))))
