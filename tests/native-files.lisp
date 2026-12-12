(in-package #:ls-compat/tests)

;;;; -- Native file lifecycle --

(ls-compat::-> tests--open-new-file () t)
(defun tests--open-new-file ()
  "Test that exclusive creation preserves native errors and closes descriptors or handles."
  (let* ((root    (tests--temporary-directory))
         (target  (merge-pathnames "new" root))
         (missing (merge-pathnames "absent/new" root)))
    (declare (ignorable missing))
    (unwind-protect
         (progn
           (ensure-directories-exist target)
           #+sbcl
           (flet ((closed-p (handle)
                    #+win32
                    (and (zerop (ls-compat.posix::win32--get-file-type handle))
                         (= 6 (ls-compat.posix::win32--get-last-error)))
                    #-win32
                    (handler-case (progn (sb-posix:fstat handle) nil)
                      (sb-posix:syscall-error (condition)
                        (= sb-posix:ebadf (sb-posix:syscall-errno condition))))))
             (let ((handle nil))
               (with-open-stream (stream (ls-compat.posix:open-new-file target))
                 (setf handle (sb-sys:fd-stream-fd stream))
                 (write-byte #xff stream))
               (tests--check (closed-p handle) "Closing the output stream leaked the handle."))
             (loop for (path reason codes) in
                     (list (list target ':exists
                                 #+win32 '(80 183) #-win32 (list sb-posix:eexist))
                           (list missing ':missing
                                 #+win32 '(3) #-win32 (list sb-posix:enoent)))
                   do (tests--check
                       (handler-case
                           (with-open-stream (stream (ls-compat.posix:open-new-file path))
                             nil)
                         (file-operation-failed (condition)
                           (and (eq ':open (ls-compat.posix:file-operation-failed-operation condition))
                                (eq reason (file-operation-failed-reason condition))
                                (member (ls-compat.posix:file-operation-failed-code condition) codes)
                                (equal path (file-error-pathname condition)))))
                       (format nil "Exclusive creation lost the native ~A error." reason)))
             (with-open-file (stream target :element-type '(unsigned-byte 8))
               (tests--check (and (eql #xff (read-byte stream nil nil))
                                  (null (read-byte stream nil nil)))
                             "A collision changed the original file."))
             (let ((path    (merge-pathnames "failed-stream" root))
                   (failure (make-condition 'simple-error :format-control "Stream construction failed."))
                   (handle  nil))
               (tests--check
                (handler-case
                     (with-open-stream (stream
                                        (ls-compat.posix::native--open-new-file
                                         path (lambda (opened &rest arguments)
                                                (declare (ignore arguments))
                                                (setf handle opened)
                                                (error failure))))
                       nil)
                  (error (condition) (eq failure condition)))
                "Exclusive creation lost the stream construction failure.")
               (tests--check (and handle (closed-p handle))
                             "Stream construction failure leaked the handle.")
               (tests--check (probe-file path)
                             "Stream construction failure removed the new file.")))
           #-sbcl
           (tests--check
            (and (handler-case
                     (with-open-stream (stream (ls-compat.posix:open-new-file target))
                       nil)
                   (unsupported-operation (condition)
                     (eq 'ls-compat.posix:open-new-file (unsupported-operation-name condition))))
                 (not (probe-file target)))
            "An unsupported backend did not report exclusive creation as unavailable.")
           nil)
      (uiop:delete-directory-tree root :validate t :if-does-not-exist ':ignore))))

(ls-compat::-> tests--native-files () t)
(defun tests--native-files ()
  "Check private creation, exact replacement/deletion, validation and dot trees."
  (let* ((root     (ls-compat.posix:make-temporary-directory (uiop:temporary-directory) "native-"))
         (source   (merge-pathnames "source" root))
         (target   (merge-pathnames "target" root))
         (dot-file (merge-pathnames ".git/objects/.keep" root)))
    (unwind-protect
         (progn
           (tests--check (= #o700 (logand #o777 (file-mode root)))
                         "Temporary directory was not private.")
           (with-open-file (stream source :direction :output) (write-string "new" stream))
           (with-open-file (stream target :direction :output) (write-string "old" stream))
           (ls-compat.posix:replace-file source target)
           (tests--check (and (not (probe-file source))
                              (string= "new" (uiop:read-file-string target)))
                         "Replacement did not move the source over its target.")
           (ls-compat.posix:remove-file target)
           (tests--check
            (handler-case (progn (ls-compat.posix:remove-file target) nil)
              (file-operation-failed (condition)
                (and (eq :missing (file-operation-failed-reason condition))
                     (eq :delete (ls-compat.posix:file-operation-failed-operation condition)))))
            "Missing-file deletion lost its typed reason.")
           (ensure-directories-exist dot-file)
           (with-open-file (stream dot-file :direction :output) (write-string "keep" stream))
           (dolist (arguments (list nil (list :validate (lambda (path)
                                                         (declare (ignore path)) nil))))
             (tests--check
              (handler-case
                  (progn (apply #'ls-compat.posix:delete-directory-tree root arguments) nil)
                (error () t))
              "Tree deletion accepted absent or failed validation.")
             (tests--check (probe-file dot-file) "Failed validation mutated a dot tree."))
           (ls-compat.posix:delete-directory-tree root :validate t)
           (tests--check (not (probe-file root)) "Tree deletion omitted dot entries.")
           (ls-compat.posix:delete-directory-tree root :validate t :if-does-not-exist :ignore)
           (tests--check
            (handler-case
                (progn (ls-compat.posix:delete-directory-tree root :validate t) nil)
              (error () t))
            "Tree deletion ignored the default missing-path policy."))
      (ls-compat.posix:delete-directory-tree root :validate t :if-does-not-exist :ignore))))

#+(and sbcl win32)
(ls-compat::-> tests--native-read-only-failures () t)
#+(and sbcl win32)
(defun tests--native-read-only-failures ()
  "Check failed deletion restores attributes while failed replacement does not."
  (let* ((root    (ls-compat.posix:make-temporary-directory (uiop:temporary-directory) "readonly-"))
         (target  (merge-pathnames "target" root))
         (missing (merge-pathnames "missing" root))
         (handle  nil))
    (unwind-protect
         (progn
           (with-open-file (stream target :direction :output) (write-string "keep" stream))
           (let* ((native     (ls-compat.posix::win32--native target))
                  (attributes (ls-compat.posix::win32--get-file-attributes native))
                  (read-only  (logior attributes ls-compat.posix::*win32-file-attribute-readonly*)))
             (tests--check (not (zerop (ls-compat.posix::win32--set-file-attributes native read-only)))
                           "Could not set the test read-only attribute.")
             ;; A handle with zero desired access never imposes a sharing restriction.
             (setf handle (ls-compat.posix::win32--create-file
                           native ls-compat.posix::*win32-generic-read* 0 nil
                           ls-compat.posix::*win32-open-existing* 0 0))
             (when (= handle ls-compat.posix::*win32-invalid-handle*)
               (error "Could not exclusively open the read-only test file."))
             (tests--check
              (handler-case (progn (ls-compat.posix:remove-file target) nil)
                (file-error () t))
              "Deletion succeeded despite an exclusive handle.")
             (tests--check (= read-only (ls-compat.posix::win32--get-file-attributes native))
                           "Failed deletion did not restore the original attributes.")
             (ls-compat.posix::win32--close-handle handle)
             (setf handle nil)
             (tests--check
              (handler-case (progn (ls-compat.posix:replace-file missing target) nil)
                (file-operation-failed () t))
              "Replacement accepted a missing source.")
             (tests--check (not (logtest (ls-compat.posix::win32--get-file-attributes native)
                                        ls-compat.posix::*win32-file-attribute-readonly*))
                           "Failed replacement restored the target read-only attribute.")
             (ls-compat.posix::win32--set-file-attributes native read-only)
             (ls-compat.posix:remove-file target)
             (tests--check (not (probe-file target)) "Read-only file deletion failed.")))
      (when handle (ls-compat.posix::win32--close-handle handle))
      (ls-compat.posix:delete-directory-tree root :validate t :if-does-not-exist :ignore))))
