(defpackage :decorator.tests (:use :cl) (:export :run-tests))
(in-package :decorator.tests)

(defun run-tests ()
  (let ((report (zebra:test :decorator.tests)))
    (unless (eq :passed (zebra:status report))
      (error "Decorator Zebra test suite failed."))
    report))

(zebra:define-test api-query-and-authentication
  (let* ((seen-url nil) (seen-headers nil)
        (decorator::*api-request*
          (lambda (url &key headers)
            (setf seen-url url seen-headers headers)
            "{\"data\":[{\"id\":\"abc123\",\"path\":\"https://w.wallhaven.cc/full/ab/wallhaven-abc123.png\"}],\"meta\":{\"seed\":\"abc123\"}}")))
    (multiple-value-bind (data meta) (decorator::search-wallpapers :query "+cats & dogs" :page 2 :key "secret")
      (zebra:true (= 1 (length data)) "one search result")
      (zebra:true (equal (gethash "seed" meta) "abc123") "metadata")
      (zebra:true (search "%2Bcats" seen-url) "query plus encoded")
      (zebra:true (search "%26" seen-url) "query ampersand encoded")
      (zebra:true (search "page=2" seen-url) "page passed")
      (zebra:true (search "sorting=toplist" seen-url) "toplist passed")
      (zebra:true (search "categories=111" seen-url) "all categories searched by default")
      (zebra:true (not (search "atleast=" seen-url)) "no implicit minimum resolution")
      (zebra:true (not (search "colors=" seen-url)) "no implicit color filter")
      (zebra:true (equal (cdr (assoc "X-API-Key" seen-headers :test #'equal)) "secret") "key header")
      (zebra:true (not (search "secret" seen-url)) "key absent from URL"))
    (decorator::search-wallpapers :page 3 :seed "abc123" :key nil)
    (zebra:true (search "sorting=random" seen-url) "random sorting")
    (zebra:true (search "purity=100" seen-url) "SFW without key")
    (zebra:true (search "page=3" seen-url) "random page")
    (zebra:true (search "seed=abc123" seen-url) "random seed")))

(zebra:define-test empty-api-results
  (let ((decorator::*api-request* (lambda (&rest args) (declare (ignore args)) "{\"data\":[],\"meta\":{}}")))
    (zebra:true (null (decorator::search-wallpapers)) "empty results")))

(zebra:define-test invalid-api-response
  (let ((decorator::*api-request* (lambda (&rest args) (declare (ignore args)) "{}")))
    (zebra:true (handler-case (progn (decorator::search-wallpapers) nil) (error () t)) "invalid response")))

(zebra:define-test downloads-and-duplicates
  (let* ((dir (merge-pathnames (format nil "decorator-test-~A/" (get-universal-time)) #P"/tmp/"))
         (db-path (merge-pathnames "index.sqlite3" dir))
         (collection (merge-pathnames "collection/" dir))
         (out (merge-pathnames "20261203/" collection))
         (record (make-hash-table :test #'equal))
         (decorator::*download-request* (lambda (url path &rest args)
                                          (declare (ignore url args))
                                          (with-open-file (s path :direction :output :if-exists :supersede
                                                             :element-type '(unsigned-byte 8))
                                            (write-sequence #(1 2 3) s)))))
    (unwind-protect
         (decorator::with-index (db db-path)
           (let ((root (decorator::canonical-root collection)))
             (setf (gethash "id" record) "abc123" (gethash "path" record) "https://w.wallhaven.cc/full/ab/wallhaven-abc123.png")
             (zebra:true (decorator::download-wallpaper record db root out) "download png")
             (zebra:true (= 1 (sqlite:execute-single db "SELECT COUNT(*) FROM files")) "register hash")
             (setf (gethash "id" record) "def456" (gethash "path" record) "https://w.wallhaven.cc/full/de/wallhaven-def456.jpg")
             (zebra:true (null (decorator::download-wallpaper record db root out)) "duplicate removed")
             (zebra:true (= 1 (length (uiop:directory-files out))) "no temporary files remain")))
      (when (uiop:directory-exists-p dir) (uiop:delete-directory-tree dir :validate t)))))

(zebra:define-test settings-persistence
  (let* ((path (merge-pathnames (format nil "decorator-settings-~A.json" (get-universal-time)) #P"/tmp/"))
         (settings (decorator::default-settings)))
    (unwind-protect
         (progn
           (decorator::set-setting settings "query" "+city")
           (decorator::set-setting settings "categories" "110")
           (decorator::save-settings settings path)
           (let ((restored (decorator::read-settings path)))
             (zebra:true (equal "+city" (gethash "query" restored)) "config query roundtrip")
             (zebra:true (equal "110" (gethash "categories" restored)) "config mask roundtrip")
             (zebra:true (null (gethash "seed" restored)) "config null roundtrip"))
           (zebra:true (handler-case (progn (decorator::set-setting settings "page" "0") nil) (error () t)) "invalid page")
           (zebra:true (handler-case (progn (decorator::set-setting settings "purity" "abc") nil) (error () t)) "invalid mask"))
      (when (probe-file path) (delete-file path)))))

(zebra:define-test interactive-menu
  (let* ((settings (decorator::default-settings))
         (input (make-string-input-stream (format nil "2~%1~%landscape~%~%4~%")))
         (output (make-string-output-stream)))
    (decorator::interactive-menu settings input output)
    (zebra:true (equal "landscape" (gethash "query" settings)) "interactive edit")
    (zebra:true (search "Download wallpapers" (get-output-stream-string output)) "interactive menu")))

(zebra:define-test desktop-theme-detection
  (flet ((fake-env (name) (cdr (assoc name '(("XDG_CURRENT_DESKTOP" . "KDE:PLASMA") ("GTK_THEME" . "Breeze-Dark")) :test #'equal))))
    (zebra:true (eq :kde (decorator::desktop-name #'fake-env)) "KDE detection")
    (zebra:true (equal "dark" (decorator::theme-mode "auto" #'fake-env)) "desktop dark detection")
    (zebra:true (equal "light" (decorator::theme-mode "light" #'fake-env)) "theme override")))

(zebra:define-test configured-search-filters
  (let* ((url nil)
        (decorator::*api-request* (lambda (uri &rest args) (declare (ignore args))
                                   (setf url uri) "{\"data\":[],\"meta\":{}}")))
    (decorator::search-wallpapers :query "city" :categories "110" :sorting "relevance" :color "ff6600" :atleast "2560x1440" :key nil)
    (zebra:true (search "categories=110" url) "configured categories")
    (zebra:true (search "sorting=relevance" url) "configured sorting")
    (zebra:true (search "colors=ff6600" url) "configured color")
    (zebra:true (search "atleast=2560x1440" url) "configured minimum resolution")))

(zebra:define-test persistent-index-reconciliation
  (let* ((dir (merge-pathnames (format nil "decorator-index-~A/" (get-universal-time)) #P"/tmp/"))
         (database (merge-pathnames "db.sqlite3" dir))
         (root (merge-pathnames "root/" dir))
         (other (merge-pathnames "other/" dir))
         (image (merge-pathnames "20261203/a.jpg" root)))
    (unwind-protect
         (progn
           (ensure-directories-exist image)
           (with-open-file (s image :direction :output :if-exists :supersede) (write-string "first" s))
           (decorator::with-index (db database)
             (multiple-value-bind (count hashed) (decorator::reconcile-index db root)
               (zebra:true (and (= count 1) (= hashed 1)) "initial indexing")))
           (decorator::with-index (db database)
             (multiple-value-bind (count hashed) (decorator::reconcile-index db root)
               (zebra:true (and (= count 1) (= hashed 0)) "persisted hash reused"))
             (with-open-file (s image :direction :output :if-exists :supersede) (write-string "changed content" s))
             (multiple-value-bind (count hashed) (decorator::reconcile-index db root)
               (zebra:true (and (= count 1) (= hashed 1)) "changed file rehashed"))
             (multiple-value-bind (count hashed) (decorator::reconcile-index db root :rebuild t)
               (zebra:true (and (= count 1) (= hashed 1)) "rebuild rehashes"))
             (decorator::reconcile-index db other)
             (zebra:true (= 1 (sqlite:execute-single db "SELECT COUNT(*) FROM files")) "roots isolated")
             (delete-file image)
             (decorator::reconcile-index db root)
             (zebra:true (= 0 (sqlite:execute-single db "SELECT COUNT(*) FROM files")) "deleted entries removed"))
           (handler-case
               (decorator::with-index (db database)
                 (sqlite:execute-non-query db "INSERT INTO files VALUES ('r','p','d',1,1)")
                 (error "forced rollback"))
             (error () nil))
           (decorator::with-index (db database)
             (zebra:true (= 0 (sqlite:execute-single db "SELECT COUNT(*) FROM files")) "failed transaction rolled back"))
           ;; A file moved before an interrupted transaction is discovered next time.
           (with-open-file (s image :direction :output :if-exists :supersede) (write-string "recovered" s))
           (decorator::with-index (db database)
             (multiple-value-bind (count hashed) (decorator::reconcile-index db root)
               (zebra:true (and (= count 1) (= hashed 1)) "recover unindexed file"))))
      (when (uiop:directory-exists-p dir) (uiop:delete-directory-tree dir :validate t)))))

