(defpackage #:ningle-fbr-test/router
  (:use #:cl
        #:rove)
  (:import-from #:ningle)
  (:import-from #:lack)
  (:import-from #:lack/test
                #:testing-app
                #:request)
  (:import-from #:ningle-fbr/router
                #:path->uri
                #:path->package
                #:path-kind
                #:pathname->path
                #:set-routes
                #:list-routes
                #:with-shared-session
                #:route-conflict-error
                #:route-conflict-error-conflicts
                #:missing-route-directory
                #:missing-not-found-handler
                #:missing-method-handlers
                #:unbound-route-handler))
(in-package #:ningle-fbr-test/router)

(deftest uri-test
  (testing "normal path"
    (ok (string= (path->uri "/foo") "/foo"))
    (ok (string= (path->uri "/foo/bar") "/foo/bar")))
  
  (testing "index path"
    (ok (string= (path->uri "/index") "/"))
    (ok (string= (path->uri "/nested/index") "/nested")))
  
  (testing "dynamic path"
    (ok (string= (path->uri "/user/<id>") "/user/:id"))
    (ok (string= (path->uri "/location/<country>/<city>") "/location/:country/:city")))

  (testing "catch-all path"
    (ok (string= (path->uri "/docs/<...>") "/docs/*"))
    (ok (string= (path->uri "/docs/<...slug>") "/docs/*"))
    (ok (string= (path->uri "/<...>") "/*"))
    (ok (string= (path->uri "/<id>/<...rest>") "/:id/*"))))

(deftest path-kind-test
  (ok (eq (path-kind "/index" "/") :static))
  (ok (eq (path-kind "/users/<id>" "/users/:id") :dynamic))
  (ok (eq (path-kind "/docs/<...>" "/docs/*") :catch-all))
  (ok (eq (path-kind "/not-found" "/not-found") :not-found)))

(deftest package-test
  (testing "normal case"
    (ok (eq (path->package "/foo" :app "routes")
            :app/routes/foo))
    (ok (eq (path->package "/foo" :app "somedir/routes")
            :app/somedir/routes/foo))))

(deftest router-test
  (testing "pathname->path"
    (ok (string= (pathname->path #P"/home/app/src/routes/foo.lisp"
                                 #P"/home/app/src/routes/")
                 "/foo")))
  
  (testing "set-routes"
    (testing-app (let ((app (make-instance 'ningle:app)))
                   (set-routes app
                               :system :ningle-fbr-test
                               :dir "routes")
                   (lack:builder app))
      (multiple-value-bind (body status headers)
          (request "/")
        (declare (ignore headers))
        (ok (string= body "ok"))
        (ok (eql status 200)))

      (multiple-value-bind (body status headers)
          (request "/hello")
        (declare (ignore headers))
        (ok (string= body "ok"))
        (ok (eql status 200)))
      
      (multiple-value-bind (body status headers)
          (request "/nested/page")
        (declare (ignore headers))
        (ok (string= body "ok"))
        (ok (eql status 200)))
      
      (multiple-value-bind (body status headers)
          (request "/users")
        (declare (ignore headers))
        (ok (string= body "ok"))
        (ok (eql status 200)))
      
      (multiple-value-bind (body status headers)
          (request "/users/bob")
        (declare (ignore headers))
        (ok (string= body "bob"))
        (ok (eql status 200)))

      (multiple-value-bind (body status headers)
          (request "/docs/intro/getting-started")
        (declare (ignore headers))
        (ok (string= body "splat=intro/getting-started"))
        (ok (eql status 200)))

      (multiple-value-bind (body status headers)
          (request "/missing")
        (declare (ignore headers))
        (ok (string= body "custom-not-found"))
        (ok (eql status 404))))))

(deftest list-routes-test
  (let ((routes (list-routes :system :ningle-fbr-test :dir "routes")))
    (testing "every detected route is reported"
      (ok (find "/" routes :key (lambda (r) (getf r :uri)) :test #'string=))
      (ok (find "/hello" routes :key (lambda (r) (getf r :uri)) :test #'string=))
      (ok (find "/users" routes :key (lambda (r) (getf r :uri)) :test #'string=))
      (ok (find "/users/:id" routes :key (lambda (r) (getf r :uri)) :test #'string=))
      (ok (find "/docs/*" routes :key (lambda (r) (getf r :uri)) :test #'string=))
      (ok (find "/not-found" routes :key (lambda (r) (getf r :uri)) :test #'string=)))

    (testing "kinds are classified"
      (ok (eq (getf (find "/" routes :key (lambda (r) (getf r :uri)) :test #'string=) :kind)
              :static))
      (ok (eq (getf (find "/users/:id" routes :key (lambda (r) (getf r :uri)) :test #'string=) :kind)
              :dynamic))
      (ok (eq (getf (find "/docs/*" routes :key (lambda (r) (getf r :uri)) :test #'string=) :kind)
              :catch-all))
      (ok (eq (getf (find "/not-found" routes :key (lambda (r) (getf r :uri)) :test #'string=) :kind)
              :not-found)))

    (testing "methods are introspected"
      (ok (equal (getf (find "/" routes :key (lambda (r) (getf r :uri)) :test #'string=) :methods)
                 '(:GET)))
      (ok (equal (getf (find "/not-found" routes :key (lambda (r) (getf r :uri)) :test #'string=) :methods)
                 '(:not-found))))

    (testing "static routes are ordered before dynamic, dynamic before catch-all"
      (let ((kinds (mapcar (lambda (r) (getf r :kind)) routes)))
        (ok (every (lambda (k) (member k '(:static :dynamic :catch-all :not-found))) kinds))
        (let ((static-pos (position :static kinds :from-end t))
              (dynamic-pos (position :dynamic kinds))
              (catch-all-pos (position :catch-all kinds)))
          (when (and static-pos dynamic-pos)
            (ok (< static-pos dynamic-pos)))
          (when (and dynamic-pos catch-all-pos)
            (ok (< dynamic-pos catch-all-pos))))))))

(deftest check-route-conflicts-test
  (testing "duplicate URIs (e.g. <id> and <name>) raise a conflict error"
    (let ((err (handler-case
                   (ningle-fbr/router::check-route-conflicts
                    '("/users/<id>" "/users/<name>"))
                 (route-conflict-error (c) c))))
      (ok (typep err 'route-conflict-error))
      (let ((conflicts (route-conflict-error-conflicts err)))
        (ok (= 1 (length conflicts)))
        (ok (string= (caar conflicts) "/users/:id"))
        (ok (equal (cdar conflicts) '("/users/<id>" "/users/<name>"))))))

  (testing "an index file and a sibling file mapping to the same URI conflict"
    (ok (signals
            (ningle-fbr/router::check-route-conflicts
             '("/users/index" "/users"))
            'route-conflict-error)))

  (testing "non-conflicting paths pass through"
    (ok (null (ningle-fbr/router::check-route-conflicts
               '("/" "/hello" "/users" "/users/<id>" "/docs/<...>"))))))

(defmacro with-empty-package ((var) &body body)
  "Bind VAR to a freshly interned, empty package and delete it afterwards."
  `(let ((,var (make-package (gensym "FBR-TEST-EMPTY-PKG-") :use nil)))
     (unwind-protect (progn ,@body)
       (delete-package ,var))))

(deftest resolve-not-found-handler-test
  (testing "signals MISSING-NOT-FOUND-HANDLER when @not-found is not exported"
    (with-empty-package (pkg)
      (ok (signals
              (ningle-fbr/router::resolve-not-found-handler pkg)
              'missing-not-found-handler))))

  (testing "signals MISSING-NOT-FOUND-HANDLER when @not-found is interned but not exported"
    (with-empty-package (pkg)
      (let ((sym (intern "@NOT-FOUND" pkg)))
        (setf (symbol-function sym) (lambda () "nope"))
        (ok (signals
                (ningle-fbr/router::resolve-not-found-handler pkg)
                'missing-not-found-handler)))))

  (testing "signals UNBOUND-ROUTE-HANDLER when @not-found is exported but has no function definition"
    (with-empty-package (pkg)
      (let ((sym (intern "@NOT-FOUND" pkg)))
        (export sym pkg)
        (ok (signals
                (ningle-fbr/router::resolve-not-found-handler pkg)
                'unbound-route-handler))))))

(deftest resolve-method-handlers-test
  (testing "signals MISSING-METHOD-HANDLERS when no @GET/@POST/... handler is exported"
    (with-empty-package (pkg)
      (ok (signals
              (ningle-fbr/router::resolve-method-handlers
               "/empty" pkg
               (ningle-fbr/router::exported-http-methods pkg))
              'missing-method-handlers))))

  (testing "signals MISSING-METHOD-HANDLERS when a handler is interned but not exported"
    (with-empty-package (pkg)
      (let ((sym (intern "@GET" pkg)))
        (setf (symbol-function sym)
              (lambda (params) (declare (ignore params)) "ok"))
        (ok (signals
                (ningle-fbr/router::resolve-method-handlers
                 "/internal" pkg
                 (ningle-fbr/router::exported-http-methods pkg))
                'missing-method-handlers)))))

  (testing "signals UNBOUND-ROUTE-HANDLER when a handler is exported but has no function definition"
    (with-empty-package (pkg)
      (let ((sym (intern "@GET" pkg)))
        (export sym pkg)
        (ok (signals
                (ningle-fbr/router::resolve-method-handlers
                 "/unbound" pkg
                 (ningle-fbr/router::exported-http-methods pkg))
                'unbound-route-handler)))))

  (testing "returns the handler of each method when all are exported and fboundp"
    (with-empty-package (pkg)
      (let ((sym (intern "@GET" pkg)))
        (setf (symbol-function sym)
              (lambda (params) (declare (ignore params)) "ok"))
        (export sym pkg)
        (ok (equal (ningle-fbr/router::resolve-method-handlers
                    "/has-handler" pkg
                    (ningle-fbr/router::exported-http-methods pkg))
                   (list (cons :GET sym))))))))


(defparameter *reload-routes-dir*
  (merge-pathnames "reload-routes/"
                   (asdf:component-pathname
                    (asdf:find-system :ningle-fbr-test))))

(defun write-reload-route (body)
  (with-open-file (s (merge-pathnames "greeting.lisp" *reload-routes-dir*)
                     :direction :output
                     :if-exists :supersede
                     :if-does-not-exist :create)
    (format s "(defpackage #:ningle-fbr-test/reload-routes/greeting~%  ~
                 (:use #:cl)~%  (:export #:@get))~%~
               (in-package #:ningle-fbr-test/reload-routes/greeting)~%~%~
               (defun @get (params)~%  (declare (ignore params))~%  ~S)~%"
            body)))

(defun set-reload-routes (app)
  ;; A real reload runs in a fresh ASDF session. Inside TEST-OP the enclosing
  ;; session would treat the already-loaded route as up to date.
  (let ((asdf::*asdf-session* nil))
    (set-routes app :system :ningle-fbr-test :dir "reload-routes")))

(deftest reload-test
  (testing "calling set-routes again picks up edits to an already-loaded route file"
    (ensure-directories-exist *reload-routes-dir*)
    (unwind-protect
         (let ((app (make-instance 'ningle:app)))
           (write-reload-route "before")
           (set-reload-routes app)
           (testing-app (lack:builder app)
             (ok (string= (request "/greeting") "before")))
           ;; ASDF compares file-write-date, which has one-second resolution.
           (sleep 1.1)
           (write-reload-route "after")
           (set-reload-routes app)
           (testing-app (lack:builder app)
             (ok (string= (request "/greeting") "after"))))
      (uiop:delete-directory-tree *reload-routes-dir* :validate t))))

(defun write-route-file (name &key (define-handler t))
  (with-open-file (s (merge-pathnames (format nil "~A.lisp" name)
                                      *reload-routes-dir*)
                     :direction :output
                     :if-exists :supersede
                     :if-does-not-exist :create)
    (format s "(defpackage #:ningle-fbr-test/reload-routes/~A~%  ~
                 (:use #:cl)~%  (:export #:@get))~%~
               (in-package #:ningle-fbr-test/reload-routes/~A)~%~
               ~:[~;~%(defun @get (params)~%  (declare (ignore params))~%  \"ok\")~%~]"
            name name define-handler)))

(defun custom-not-found-p (app)
  (and (find-method #'ningle:not-found '() `((eql ,app)) nil) t))

(deftest replace-test
  (ensure-directories-exist *reload-routes-dir*)
  (unwind-protect
       (progn
         (write-route-file "added")
         (testing "only the routes under dir are left on the app"
           (let ((app (make-instance 'ningle:app)))
             (set-routes app :system :ningle-fbr-test :dir "routes")
             (set-reload-routes app)
             (ok (null (ningle:route app "/hello")))
             (ok (ningle:route app "/added"))
             (ok (not (custom-not-found-p app)))))
         (testing "the custom 404 handler is installed again"
           (let ((app (make-instance 'ningle:app)))
             (set-routes app :system :ningle-fbr-test :dir "routes")
             (set-routes app :system :ningle-fbr-test :dir "routes")
             (ok (custom-not-found-p app)))))
    (uiop:delete-directory-tree *reload-routes-dir* :validate t)))

(deftest failed-set-routes-test
  (ensure-directories-exist *reload-routes-dir*)
  (unwind-protect
       (progn
         (write-route-file "sound")
         (write-route-file "unbound" :define-handler nil)
         (testing "an invalid route file leaves the app as it was"
           (let ((app (make-instance 'ningle:app)))
             (set-routes app :system :ningle-fbr-test :dir "routes")
             (ok (signals (set-reload-routes app) 'unbound-route-handler))
             (ok (ningle:route app "/hello"))
             (ok (null (ningle:route app "/sound")))
             (ok (custom-not-found-p app)))))
    (uiop:delete-directory-tree *reload-routes-dir* :validate t)))

(deftest missing-directory-test
  (testing "a directory that does not exist leaves the app as it was"
    (let ((app (make-instance 'ningle:app)))
      (set-routes app :system :ningle-fbr-test :dir "routes")
      (ok (signals (set-routes app :system :ningle-fbr-test :dir "no-such-dir")
                   'missing-route-directory))
      (ok (ningle:route app "/hello"))
      (ok (custom-not-found-p app)))))


(defun call-with-load-system (function thunk)
  (let ((original (fdefinition 'ningle-fbr/router::load-system)))
    (unwind-protect
         (progn
           (setf (fdefinition 'ningle-fbr/router::load-system) function)
           (funcall thunk))
      (setf (fdefinition 'ningle-fbr/router::load-system) original))))

(deftest shared-session-test
  (testing "all route files are loaded in one ASDF session"
    (let ((sessions '())
          (asdf::*asdf-session* nil))
      (call-with-load-system
       (lambda (system)
         (push asdf::*asdf-session* sessions)
         (asdf:load-system system))
       (lambda ()
         (list-routes :system :ningle-fbr-test :dir "routes")))
      (ok (< 1 (length sessions)))
      (ok (first sessions))
      (ok (every (lambda (session) (eq session (first sessions)))
                 sessions)))))

(defun call-recording-sessions (thunk)
  (let ((sessions '())
        (asdf::*asdf-session* nil))
    (call-with-load-system
     (lambda (system)
       (pushnew asdf::*asdf-session* sessions)
       (asdf:load-system system))
     thunk)
    sessions))

(defun list-test-routes (&optional (dir "routes"))
  (list-routes :system :ningle-fbr-test :dir dir))

(deftest with-shared-session-test
  (testing "calls outside the form use a session each"
    (ok (= 2 (length (call-recording-sessions
                      (lambda ()
                        (list-test-routes)
                        (list-test-routes)))))))
  (testing "calls in the form share one session"
    (let ((sessions (call-recording-sessions
                     (lambda ()
                       (with-shared-session
                         (list-test-routes)
                         (with-shared-session
                           (list-test-routes))
                         (list-test-routes))))))
      (ok (= 1 (length sessions)))
      (ok (first sessions))))
  (testing "each evaluation of the form uses a new session"
    (ok (= 2 (length (call-recording-sessions
                      (lambda ()
                        (loop repeat 2
                              do (with-shared-session
                                   (list-test-routes)))))))))
  (testing "other code in the form runs outside the session"
    (let ((asdf::*asdf-session* nil))
      (with-shared-session
        (ok (null asdf::*asdf-session*))
        (list-test-routes)
        (ok (null asdf::*asdf-session*)))))
  (testing "the session of an enclosing ASDF operation is used"
    (let ((asdf::*asdf-session* nil)
          (sessions '()))
      (ningle-fbr/router::call-with-asdf-session
       (lambda ()
         (let ((enclosing asdf::*asdf-session*))
           (call-with-load-system
            (lambda (system)
              (pushnew asdf::*asdf-session* sessions)
              (asdf:load-system system))
            (lambda ()
              (with-shared-session
                (list-test-routes))))
           (ok (equal sessions (list enclosing)))))))))

(deftest with-shared-session-reload-test
  (ensure-directories-exist *reload-routes-dir*)
  (unwind-protect
       (let ((app (make-instance 'ningle:app))
             (other (make-instance 'ningle:app))
             (asdf::*asdf-session* nil))
         (flet ((install ()
                  (with-shared-session
                    (set-routes other :system :ningle-fbr-test :dir "routes")
                    (set-routes app :system :ningle-fbr-test
                                    :dir "reload-routes")))
                (greeting ()
                  (testing-app (lack:builder app)
                    (request "/greeting"))))
           (testing "an edit made before the form is evaluated again is picked up"
             (sleep 1.1)
             (write-reload-route "before")
             (install)
             (ok (ningle:route other "/hello"))
             (ok (string= (greeting) "before"))
             (sleep 1.1)
             (write-reload-route "after")
             (install)
             (ok (string= (greeting) "after")))
           (testing "a session in which a route file failed is not used again"
             (let ((sessions '())
                   (fail t))
               (call-with-load-system
                (lambda (system)
                  (pushnew asdf::*asdf-session* sessions)
                  (when (shiftf fail nil)
                    (error "It does not load"))
                  (asdf:load-system system))
                (lambda ()
                  (with-shared-session
                    (ok (signals (list-test-routes)))
                    (ok (list-test-routes)))))
               (ok (= 2 (length sessions)))))))
    (uiop:delete-directory-tree *reload-routes-dir* :validate t)))

(defvar *load-count* 0)

(defparameter *late-library-dir*
  (uiop:subpathname (uiop:temporary-directory) "ningle-fbr-late-library/"))

(defun write-late-library ()
  (ensure-directories-exist *late-library-dir*)
  (with-open-file (s (merge-pathnames "ningle-fbr-late-library.asd"
                                      *late-library-dir*)
                     :direction :output
                     :if-exists :supersede)
    (format s "(defsystem \"ningle-fbr-late-library\"~%  ~
                 :components ((:file \"package\")))~%"))
  (with-open-file (s (merge-pathnames "package.lisp" *late-library-dir*)
                     :direction :output
                     :if-exists :supersede)
    (format s "(defpackage #:ningle-fbr-late-library (:use #:cl))~%~
               (incf ningle-fbr-test/router::*load-count*)~%")))

(defun write-late-library-route ()
  (ensure-directories-exist *reload-routes-dir*)
  (with-open-file (s (merge-pathnames "late.lisp" *reload-routes-dir*)
                     :direction :output
                     :if-exists :supersede)
    (format s "(defpackage #:ningle-fbr-test/reload-routes/late~%  ~
                 (:use #:cl)~%  ~
                 (:import-from #:ningle-fbr-late-library)~%  ~
                 (:export #:@get))~%~
               (in-package #:ningle-fbr-test/reload-routes/late)~%~%~
               (defun @get (params)~%  (declare (ignore params))~%  \"ok\")~%")))

(deftest missing-library-test
  (let ((asdf:*central-registry* asdf:*central-registry*)
        (asdf::*asdf-session* nil)
        (calls 0))
    (unwind-protect
         (progn
           (write-late-library-route)
           (testing "a library that cannot be found signals the error of ASDF"
             (call-with-load-system
              (lambda (system)
                (incf calls)
                (asdf:load-system system))
              (lambda ()
                (ok (signals (list-routes :system :ningle-fbr-test
                                          :dir "reload-routes")
                             'asdf:missing-component))))
             (ok (= calls 2)))
           (testing "a library installed after ASDF did not find it is loaded"
             (write-late-library)
             (call-with-load-system
              (lambda (system)
                (asdf:find-system "ningle-fbr-late-library" nil)
                (pushnew *late-library-dir* asdf:*central-registry*
                         :test #'equal)
                (asdf:load-system "ningle-fbr-late-library")
                (asdf:load-system system))
              (lambda ()
                (ningle-fbr/router::call-with-asdf-session
                 (lambda ()
                   (setf *load-count* 0)
                   (asdf:find-system "ningle-fbr-no-such-library" nil)
                   (loop repeat 2
                         do (ok (equal (mapcar (lambda (route) (getf route :uri))
                                               (list-routes
                                                :system :ningle-fbr-test
                                                :dir "reload-routes"))
                                       '("/late"))))
                   (ok (= *load-count* 1))))))))
      (asdf:clear-system "ningle-fbr-late-library")
      (asdf:clear-system "ningle-fbr-test/reload-routes/late")
      (uiop:delete-directory-tree *reload-routes-dir*
                                  :validate t :if-does-not-exist :ignore)
      (uiop:delete-directory-tree *late-library-dir*
                                  :validate t :if-does-not-exist :ignore))))

(deftest with-shared-session-retry-test
  (ensure-directories-exist *reload-routes-dir*)
  (unwind-protect
       (testing "a route file fixed after the second call failed is loaded by a retry"
         (let ((asdf::*asdf-session* nil)
               (retries 0))
           (with-open-file (s (merge-pathnames "retried.lisp"
                                               *reload-routes-dir*)
                              :direction :output
                              :if-exists :supersede)
             (format s "(in-package #:cl-user)~%"))
           (with-shared-session
             (list-test-routes)
             (ok (equal (mapcar (lambda (route) (getf route :uri))
                                (block routes
                                  (handler-bind
                                      ((error
                                         (lambda (condition)
                                           (let ((retry (find-restart
                                                         'asdf/session::retry
                                                         condition)))
                                             (when (or (null retry)
                                                       (< 1 (incf retries)))
                                               (return-from routes nil))
                                             (write-route-file "retried")
                                             (invoke-restart retry)))))
                                    (list-test-routes "reload-routes"))))
                        '("/retried")))
             (ok (= retries 1))
             (ok (list-test-routes)))))
    (asdf:clear-system "ningle-fbr-test/reload-routes/retried")
    (uiop:delete-directory-tree *reload-routes-dir* :validate t)))

(deftest with-shared-session-missing-library-test
  (let ((asdf:*central-registry* asdf:*central-registry*)
        (asdf::*asdf-session* nil)
        (sessions '()))
    (unwind-protect
         (testing "a library installed during the second call is loaded"
           (write-late-library-route)
           (write-late-library)
           (setf *load-count* 0)
           (call-with-load-system
            (lambda (system)
              (when (search "/late" (string-downcase system))
                (asdf:find-system "ningle-fbr-late-library" nil)
                (pushnew *late-library-dir* asdf:*central-registry*
                         :test #'equal))
              (push asdf::*asdf-session* sessions)
              (asdf:load-system system))
            (lambda ()
              (with-shared-session
                (ok (list-test-routes))
                (ok (equal (mapcar (lambda (route) (getf route :uri))
                                   (list-test-routes "reload-routes"))
                           '("/late")))
                (ok (list-test-routes)))))
           (ok (= *load-count* 1))
           (ok (member nil sessions))
           (ok (first sessions))
           (ok (not (eq (first sessions) (first (last sessions))))))
      (asdf:clear-system "ningle-fbr-late-library")
      (asdf:clear-system "ningle-fbr-test/reload-routes/late")
      (uiop:delete-directory-tree *reload-routes-dir*
                                  :validate t :if-does-not-exist :ignore)
      (uiop:delete-directory-tree *late-library-dir*
                                  :validate t :if-does-not-exist :ignore))))

(deftest quicklisp-try-again-test
  (if (find-package '#:quicklisp-client)
      (let ((asdf:*central-registry* asdf:*central-registry*)
            (asdf::*asdf-session* nil)
            (errors 0))
        (unwind-protect
             (progn
               (write-late-library-route)
               (testing "a library added before trying again is loaded"
                 (ok (equal (mapcar (lambda (route) (getf route :uri))
                                    (block routes
                                      (handler-bind
                                          ((error
                                             (lambda (condition)
                                               (when (< 1 (incf errors))
                                                 (return-from routes nil))
                                               (write-late-library)
                                               (push *late-library-dir*
                                                     asdf:*central-registry*)
                                               (continue condition))))
                                        (list-routes :system :ningle-fbr-test
                                                     :dir "reload-routes"))))
                            '("/late")))
                 (ok (= errors 1))))
          (asdf:clear-system "ningle-fbr-late-library")
          (asdf:clear-system "ningle-fbr-test/reload-routes/late")
          (uiop:delete-directory-tree *reload-routes-dir*
                                      :validate t :if-does-not-exist :ignore)
          (uiop:delete-directory-tree *late-library-dir*
                                      :validate t :if-does-not-exist :ignore)))
      (skip "Quicklisp is not loaded")))

(deftest broken-route-test
  (ensure-directories-exist *reload-routes-dir*)
  (unwind-protect
       (let ((asdf::*asdf-session* nil))
         (setf *load-count* 0)
         (with-open-file (s (merge-pathnames "broken.lisp" *reload-routes-dir*)
                            :direction :output
                            :if-exists :supersede)
           (format s "(defpackage #:ningle-fbr-test/reload-routes/broken~%  ~
                        (:use #:cl)~%  (:export #:@get))~%~
                      (in-package #:ningle-fbr-test/reload-routes/broken)~%~
                      (incf ningle-fbr-test/router::*load-count*)~%~
                      (error \"broken route\")~%"))
         (flet ((load-error ()
                  (handler-case
                      (progn
                        (list-routes :system :ningle-fbr-test
                                     :dir "reload-routes")
                        "")
                    (error (condition)
                      (princ-to-string condition)))))
           (testing "a broken route file is loaded once and signals its own error"
             (ok (search "broken route" (load-error)))
             (ok (= *load-count* 1)))
           (testing "a system the app did not find before does not matter"
             (setf *load-count* 0)
             (ningle-fbr/router::call-with-asdf-session
              (lambda ()
                (asdf:load-system "ningle-fbr")
                (asdf:find-system "ningle-fbr-no-such-library" nil)
                (ok (search "broken route" (load-error)))))
             (ok (= *load-count* 1)))))
    (asdf:clear-system "ningle-fbr-test/reload-routes/broken")
    (uiop:delete-directory-tree *reload-routes-dir* :validate t)))

(defparameter *circular-app-dir*
  (uiop:subpathname (uiop:temporary-directory) "ningle-fbr-circular/"))

(defun write-circular-app ()
  (ensure-directories-exist (uiop:subpathname *circular-app-dir* "routes/"))
  (flet ((write-file (name control)
           (with-open-file (s (uiop:subpathname *circular-app-dir* name)
                              :direction :output
                              :if-exists :supersede)
             (format s control))))
    (write-file "ningle-fbr-circular.asd"
                "(defsystem \"ningle-fbr-circular\"~%  ~
                   :class :package-inferred-system~%  ~
                   :depends-on (\"ningle-fbr-circular/app\"))~%")
    (write-file "app.lisp"
                "(defpackage #:ningle-fbr-circular/app (:use #:cl))~%~
                 (in-package #:ningle-fbr-circular/app)~%~
                 (when (< 3 (incf ningle-fbr-test/router::*load-count*))~%  ~
                   (error \"The app is loaded again and again\"))~%~
                 (asdf:find-system \"ningle-fbr-no-such-library\" nil)~%~
                 (ningle-fbr/router:list-routes :system :ningle-fbr-circular~%~
                                                :dir \"routes\")~%")
    (write-file "routes/index.lisp"
                "(defpackage #:ningle-fbr-circular/routes/index~%  ~
                   (:use #:cl)~%  ~
                   (:import-from #:ningle-fbr-circular/app)~%  ~
                   (:export #:@get))~%")))

(deftest circular-dependency-test
  (let ((asdf:*central-registry* (cons *circular-app-dir*
                                       asdf:*central-registry*))
        (asdf::*asdf-session* nil))
    (unwind-protect
         (progn
           (setf *load-count* 0)
           (write-circular-app)
           (testing "a route file that depends on the app being loaded signals"
             (ok (signals (asdf:load-system "ningle-fbr-circular")
                          'asdf:circular-dependency))
             (ok (= *load-count* 1))))
      (dolist (name '("ningle-fbr-circular/routes/index"
                      "ningle-fbr-circular/app"
                      "ningle-fbr-circular"))
        (asdf:clear-system name))
      (uiop:delete-directory-tree *circular-app-dir*
                                  :validate t :if-does-not-exist :ignore))))
