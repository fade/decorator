(defpackage :decorator
  (:use :cl :net.didierverna.clon)
  (:export :-main))
(in-package :decorator)

;; Filled by the executable build; ordinary ASDF loads retain explicit fallbacks.
(defvar *build-revision* "unknown")
(defvar *build-date* "unknown")
(defvar *build-version* nil)

(defun capture-build-metadata ()
  "Capture source revision and UTC timestamp before saving the executable."
  (let* ((root (asdf:system-source-directory :decorator))
         (git-present (probe-file (merge-pathnames ".git" root))))
    (setf *build-version* (asdf:component-version (asdf:find-system :decorator))
          *build-revision*
          (if git-present
              (handler-case
                  (let* ((revision (string-trim '(#\Newline #\Return)
                                    (uiop:run-program (list "git" "-C" (namestring root) "rev-parse" "HEAD")
                                                      :output :string :error-output nil)))
                         (changes (uiop:run-program (list "git" "-C" (namestring root) "status" "--porcelain" "--untracked-files=no")
                                                    :output :string :error-output nil)))
                    (concatenate 'string revision (if (plusp (length changes)) "-dirty" "")))
                (error () "unknown"))
              "unknown"))
    (multiple-value-bind (second minute hour day month year)
        (decode-universal-time (get-universal-time) 0)
      (setf *build-date* (format nil "~4,'0D-~2,'0D-~2,'0DT~2,'0D:~2,'0D:~2,'0DZ"
                                 year month day hour minute second)))))

(defun print-version (&optional (stream *standard-output*))
  (format stream "decorator ~A~%SBCL: ~A~%Git: ~A~%Built: ~A~%"
          (or *build-version* (asdf:component-version (asdf:find-system :decorator)))
          (lisp-implementation-version) *build-revision* *build-date*))

(defparameter *api-url* "https://wallhaven.cc/api/v1/search")
(defvar *api-request* #'dex:get)
(defvar *download-request* #'dex:fetch)
(defvar *sleep-function* #'sleep)

(defun request-api (url key)
  "Fetch API JSON, retrying rate limits a bounded number of times."
  (loop for attempt from 0 to 3 do
    (handler-case
        (return (funcall *api-request* url
                         :headers (when (and key (plusp (length key)))
                                    (list (cons "X-API-Key" key)))))
      (dex:http-request-failed (condition)
        (let ((status (dex:response-status condition)))
          (cond ((and (= status 429) (< attempt 3))
                 (funcall *sleep-function* (* 2 (expt 2 attempt))))
                ((= status 401) (error "Wallhaven rejected the API key or requested purity (HTTP 401)."))
                (t (error "Wallhaven API request failed (HTTP ~D)." status))))))))

(defun search-wallpapers (&key query (page 1) seed (key (uiop:getenv "WALLHAVEN_API_KEY"))
                               categories purity sorting atleast top-range color)
  "Return the result list and metadata for one API page."
  (unless (and (integerp page) (plusp page)) (error "Page must be a positive integer."))
  (let* ((searchp (and query (plusp (length (string-trim '(#\Space #\Tab #\Newline) query)))))
         (params (append `(("page" . ,(princ-to-string page))
                           ("categories" . ,(or categories "111"))
                           ("purity" . ,(or purity (if (and searchp key (plusp (length key))) "101" "100")))
                           ("sorting" . ,(or sorting (if searchp "toplist" "random"))))
                         (when searchp `(("q" . ,query)))
                         (when atleast `(("atleast" . ,atleast)))
                         (when color `(("colors" . ,color)))
                         (when (string= (or sorting (if searchp "toplist" "random")) "toplist")
                           `(("topRange" . ,(or top-range "1y")) ("order" . "desc")))
                         (when seed `(("seed" . ,seed)))))
         (url (format nil "~A?~A" *api-url* (quri:url-encode-params params)))
         (response (yason:parse (request-api url key))))
    (unless (hash-table-p response) (error "Invalid Wallhaven API response: expected object."))
    (multiple-value-bind (data present) (gethash "data" response)
      (unless (and present (listp data) (hash-table-p (gethash "meta" response)))
        (error "Invalid Wallhaven API response: missing data or metadata."))
      (values data (gethash "meta" response)))))

(defun sha1-file (path)
  (let ((digest (ironclad:make-digest :sha1)) (buffer (make-array 65536 :element-type '(unsigned-byte 8))))
    (with-open-file (stream path :element-type '(unsigned-byte 8))
      (loop for count = (read-sequence buffer stream) while (plusp count)
            do (ironclad:update-digest digest buffer :end count)))
    (ironclad:byte-array-to-hex-string (ironclad:produce-digest digest))))

(defun xdg-base-directory (variable fallback)
  "Return VARIABLE as an absolute directory, or FALLBACK under the user's home."
  (let ((value (uiop:getenv variable)))
    (if (and value (plusp (length value)) (uiop:absolute-pathname-p (pathname value)))
        (uiop:ensure-directory-pathname value)
        (merge-pathnames fallback (user-homedir-pathname)))))

(defvar *storage-root* nil)
(defun storage-root ()
  (or *storage-root*
      (let ((legacy (merge-pathnames "Desktop_pics/" (user-homedir-pathname))))
        (if (uiop:directory-exists-p legacy)
            legacy
            (merge-pathnames "decorator/wallpapers/" (xdg-base-directory "XDG_DATA_HOME" ".local/share/"))))))
(defun dated-directory ()
  (merge-pathnames (format nil "~A/" (simple-date-time:YYYYMMDD
                                     (simple-date-time:from-universal-time (get-universal-time))))
                   (storage-root)))

(defun download-wallpaper (wallpaper database root directory)
  "Download to a temporary file and retain it only if its content is new."
  (unless (hash-table-p wallpaper) (error "Invalid wallpaper record."))
  (let* ((id (gethash "id" wallpaper)) (url (gethash "path" wallpaper)))
    (unless (and (stringp id) (plusp (length id))
                 (every #'alphanumericp id) (stringp url)
                 (or (uiop:string-prefix-p "https://w.wallhaven.cc/" url)))
      (error "Invalid wallpaper ID or image URL."))
    (let* ((extension (pathname-type (quri:uri-path (quri:uri url))))
           (destination (merge-pathnames (format nil "wallhaven-~A.~A" id extension) directory)))
      (unless (member extension '("jpg" "jpeg" "png") :test #'string-equal)
        (error "Unsupported wallpaper image type for ~A." id))
      (ensure-directories-exist destination)
      (when (probe-file destination)
        (format t "Already exists: ~A~%" destination)
        (return-from download-wallpaper nil))
      (uiop:with-temporary-file (:pathname temp :directory directory :keep t)
        (unwind-protect
             (progn
               (funcall *download-request* url temp :if-exists :supersede)
               (let ((hash (sha1-file temp)))
                 (if (index-duplicate database root hash)
                     (format t "Duplicate of ~A~%" (index-duplicate database root hash))
                     (progn (rename-file temp destination)
                            (record-download database root destination hash)
                            (format t "Downloaded ~A~%" destination)
                            destination))))
          (when (probe-file temp) (delete-file temp)))))))

