(defpackage :graphene-test
  (:use :fiveam :common-lisp)
  (:import-from :glib-test #:run*
                           #:approx-equal
                           #:*first-run-testsuite*)
  (:export #:run*
           #:approx-equal
           #:*first-run-testsuite*))

(in-package :graphene-test)

(def-suite graphene-suite)
(in-suite graphene-suite)

;;; 2026-09-13
