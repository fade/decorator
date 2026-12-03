(in-package :decorator)

(defun default-index-path ()
  (merge-pathnames "decorator/images.sqlite3"
                   (xdg-base-directory "XDG_DATA_HOME" ".local/share/")))

(defmacro with-index ((database path) &body body)
  "Open and serialize an index operation, rolling back on failure."
  `(let ((index-path (uiop:ensure-absolute-pathname (pathname ,path) (uiop:getcwd))))
     (ensure-directories-exist index-path)
     (sqlite:with-open-database (,database index-path :busy-timeout 60000)
       (sqlite:execute-non-query ,database "BEGIN IMMEDIATE")
       (let ((committed nil))
         (unwind-protect
              (multiple-value-prog1
                  (progn (initialize-index ,database) ,@body)
                (sqlite:execute-non-query ,database "COMMIT")
                (setf committed t))
           (unless committed (sqlite:execute-non-query ,database "ROLLBACK")))))))

(defun initialize-index (db)
  (let ((version (sqlite:execute-single db "PRAGMA user_version")))
    (unless (member version '(0 1))
      (error "Unsupported image index schema version ~A." version))
    (when (zerop version)
      (sqlite:execute-non-query db "CREATE TABLE files (root TEXT NOT NULL, path TEXT NOT NULL, digest TEXT NOT NULL, size INTEGER NOT NULL, mtime INTEGER NOT NULL, PRIMARY KEY (root, path))")
      (sqlite:execute-non-query db "CREATE INDEX files_by_digest ON files (root, digest)")
      (sqlite:execute-non-query db "PRAGMA user_version = 1"))))

(defun canonical-root (root)
  (let ((directory (uiop:ensure-directory-pathname
                    (uiop:ensure-absolute-pathname root (uiop:getcwd)))))
    (ensure-directories-exist (merge-pathnames ".index-placeholder" directory))
    (namestring (truename directory))))

(defun file-metadata (file)
  (with-open-file (stream file :element-type '(unsigned-byte 8))
    (values (file-length stream) (or (file-write-date file) (error "Cannot determine modification time: ~A" file)))))

(defun index-file (db root file &key force)
  (let ((path (namestring file)))
    (multiple-value-bind (size mtime) (file-metadata file)
      (let ((existing (first (sqlite:execute-to-list db "SELECT size, mtime FROM files WHERE root = ? AND path = ?" root path))))
        (unless (and (not force) existing (= size (first existing)) (= mtime (second existing)))
          (let ((digest (sha1-file file)))
            (multiple-value-bind (new-size new-mtime) (file-metadata file)
              (unless (and (= size new-size) (= mtime new-mtime))
                (error "File changed while hashing: ~A" file))
              (sqlite:execute-non-query db "INSERT OR REPLACE INTO files (root, path, digest, size, mtime) VALUES (?, ?, ?, ?, ?)" root path digest size mtime))
            t))))))

(defun reconcile-index (db root &key rebuild)
  "Index visible immediate subdirectories; return files visited and rehashed."
  (let ((root (canonical-root root)) (visited 0) (hashed 0))
    (when rebuild (sqlite:execute-non-query db "DELETE FROM files WHERE root = ?" root))
    (sqlite:execute-non-query db "CREATE TEMP TABLE IF NOT EXISTS seen_paths (path TEXT PRIMARY KEY)")
    (sqlite:execute-non-query db "DELETE FROM seen_paths")
    (dolist (dir (uiop:subdirectories (pathname root)))
      (let ((name (car (last (pathname-directory dir)))))
        (unless (and (stringp name) (plusp (length name)) (char= #\. (char name 0)))
          (dolist (file (uiop:directory-files dir))
            (incf visited)
            (when (index-file db root file) (incf hashed))
            (sqlite:execute-non-query db "INSERT OR IGNORE INTO seen_paths (path) VALUES (?)" (namestring file))))))
    (sqlite:execute-non-query db "DELETE FROM files WHERE root = ? AND path NOT IN (SELECT path FROM seen_paths)" root)
    (values visited hashed)))

(defun index-duplicate (db root digest)
  (sqlite:execute-single db "SELECT path FROM files WHERE root = ? AND digest = ? LIMIT 1" root digest))
(defun record-download (db root file digest)
  (multiple-value-bind (size mtime) (file-metadata file)
    (sqlite:execute-non-query db "INSERT OR REPLACE INTO files (root, path, digest, size, mtime) VALUES (?, ?, ?, ?, ?)"
                              root (namestring file) digest size mtime)))
