;;; ----------------------------------------------------------------------------
;;; graphene.quad.lisp
;;;
;;; The documentation in this file is taken from the GRAPHENE Reference Manual
;;; and modified to document the Lisp binding to the Graphene library, see
;;; <https://ebassi.github.io/graphene/docs/>. The API documentation for the
;;; Lisp binding is available at <http://www.crategus.com/books/cl-cffi-gtk4/>.
;;;
;;; Copyright (C) 2022 - 2025 Dieter Kaiser
;;;
;;; Permission is hereby granted, free of charge, to any person obtaining a
;;; copy of this software and associated documentation files (the "Software"),
;;; to deal in the Software without restriction, including without limitation
;;; the rights to use, copy, modify, merge, publish, distribute, sublicense,
;;; and/or sell copies of the Software, and to permit persons to whom the
;;; Software is furnished to do so, subject to the following conditions:
;;;
;;; The above copyright notice and this permission notice shall be included in
;;; all copies or substantial portions of the Software.
;;;
;;; THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
;;; IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
;;; FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL
;;; THE AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER
;;; LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING
;;; FROM, OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER
;;; DEALINGS IN THE SOFTWARE.
;;; ----------------------------------------------------------------------------
;;;
;;; Quad
;;;
;;;     Four-vertex quadrilateral
;;;
;;; Types and Values
;;;
;;;     graphene_quad_t
;;;
;;; Functions
;;;
;;;     graphene_quad_alloc
;;;     graphene_quad_free
;;;     graphene_quad_init
;;;     graphene_quad_init_from_rect
;;;     graphene_quad_init_from_points
;;;     graphene_quad_contains
;;;     graphene_quad_bounds
;;;     graphene_quad_get_point
;;; ----------------------------------------------------------------------------

(in-package :graphene)

;; TODO: The initialization from a list of points is not implemented

(defmacro with-quad ((var &rest args) &body body)
 #+liber-documentation
 "@version{2025-08-10}
  @syntax{(graphene:with-quad (q) body) => result}
  @syntax{(graphene:with-quad (q r) body) => result}
  @syntax{(graphene:with-quad (q p0 p1 p2 p3) body) => result}
  @argument[q]{a @sym{graphene:quad-t} instance to create and initialize}
  @argument[r]{a @sym{graphene:rect-t} instance}
  @argument[p0]{a @sym{graphene:point-t} instance for the first point}
  @argument[p1]{a @sym{graphene:point-t} instance for the second point}
  @argument[p2]{a @sym{graphene:point-t} instance for the third point}
  @argument[p3]{a @sym{graphene:point-t} instance for the fourth point}
  @begin{short}
    The @fun{graphene:with-quad} macro allocates a new @sym{graphene:quad-t}
    instance, initializes the quadrilateral with the given values and executes
    the body that uses the quadrilateral.
  @end{short}
  After execution of the body the allocated memory for the quadrilateral is
  released.

  If no argument is given, the components of the quadrilateral are initialized
  to zeros. The initialization with four points uses the
  @fun{graphene:quad-init} function. The initialization from a rectangle is done
  with the @fun{graphene:quad-init-from-rect} function.
  @begin[Notes]{dictionary}
    The memory is allocated with the @fun{graphene:quad-alloc} function and
    released with the @fun{graphene:quad-free} function.
  @end{dictionary}
  @see-symbol{graphene:quad-t}
  @see-symbol{graphene:point-t}
  @see-macro{graphene:with-quads}
  @see-function{graphene:quad-alloc}
  @see-function{graphene:quad-free}"
  (cond ((null args)
        ;; No arguments, the default is initialization with zeros
        `(let ((,var (quad-alloc)))
           (unwind-protect
             (quad-init-from-rect ,var (rect-zero))
             (progn ,@body)
             (quad-free ,var))))
        ((null (second args))
         ;; One argument of type rect-t
         (dbind (arg1 &optional type1 &rest rest1) (mklist (first args))
           (declare (ignore rest1))
           (cond ((eq type1 'rect-t)
                  ;; One argument of type rect-t
                  `(let ((,var (quad-alloc)))
                     (setf ,var (quad-init-from-rect ,var ,arg1))
                     (unwind-protect
                       (progn ,@body)
                       (quad-free ,var))))
                 (t
                  ;; One argument with no type, default is rect-t
                  `(let ((,var (quad-alloc)))
                     (setf ,var (quad-init-from-rect ,var ,@args))
                     (unwind-protect
                       (progn ,@body)
                       (quad-free ,var)))))))
         ((null (fifth args))
          ;; Four arguments for the points, use quad-init
          `(let ((,var (quad-alloc)))
             (setf ,var (quad-init ,var ,@args))
             (unwind-protect
               (progn ,@body)
               (quad-free ,var))))
        (t
         (error "Syntax error in GRAPHENE:WITH-QUAD"))))

(export 'with-quad)

(defmacro with-quads (vars &body body)
 #+liber-documentation
 "@version{2025-08-10}
  @syntax{(graphene:with-quads (q1 q2 q3 ... qn) body) => result}
  @argument[q1 ... qn]{newly created @sym{graphene:quad-t} instances}
  @argument[body]{a body that uses the bindings @arg{q1 ... qn}}
  @begin{short}
    The @fun{graphene:with-quads} macro creates new variable bindings and
    executes the body that use these bindings.
  @end{short}
  The macro performs the bindings sequentially, like the @sym{let*} macro.

  Each quadrilateral can be initialized with values using the syntax for the
  @fun{graphene:with-quad} macro. See also the
  @fun{graphene:with-quad} documentation.
  @see-symbol{graphene:quad-t}
  @see-macro{graphene:with-quad}"
  (if vars
      (let ((var (if (listp (first vars)) (first vars) (list (first vars)))))
        `(with-quad ,var
           (with-quads ,(rest vars)
             ,@body)))
      `(progn ,@body)))

(export 'with-quads)

;;; ----------------------------------------------------------------------------
;;; graphene_quad_t
;;; ----------------------------------------------------------------------------

(cffi:defcstruct quad-t)

#+liber-documentation
(setf (liber:alias-for-symbol 'quad-t)
      "CStruct"
      (liber:symbol-documentation 'quad-t)
 "@version{2025-08-10}
  @begin{declaration}
(cffi:defcstruct quad-t)
  @end{declaration}
  @begin{short}
    A 4 vertex quadrilateral, as represented by four @sym{graphene:point-t}
    instances.
  @end{short}
  @see-symbol{graphene:point-t}")

(export 'quad-t)

;;; ----------------------------------------------------------------------------
;;;graphene_quad_alloc
;;; ----------------------------------------------------------------------------

(cffi:defcfun ("graphene_quad_alloc" quad-alloc)
    (:pointer (:struct quad-t))
 #+liber-documentation
 "@version{2025-08-10}
  @return{The newly allocated @sym{graphene:quad-t} instance.}
  @begin{short}
    Allocates a new @sym{graphene:quad-t} instance.
  @end{short}
  The contents of the returned instance are undefined.
  @see-symbol{graphene:quad-t}
  @see-function{graphene:quad-free}")

(export 'quad-alloc)

;;; ----------------------------------------------------------------------------
;;;graphene_quad_free
;;; ----------------------------------------------------------------------------

(cffi:defcfun ("graphene_quad_free" quad-free) :void
 #+liber-documentation
 "@version{2025-08-10}
  @argument[q]{a @sym{graphene:quad-t} instance}
  @begin{short}
    Frees the resources allocated by the @fun{graphene:quad-alloc} function.
  @end{short}
  @see-symbol{graphene:quad-t}
  @see-function{graphene:quad-alloc}"
  (q (:pointer (:struct quad-t))))

(export 'quad-free)

;;; ----------------------------------------------------------------------------
;;; graphene_quad_init
;;; ----------------------------------------------------------------------------

(cffi:defcfun ("graphene_quad_init" quad-init) (:pointer (:struct quad-t))
 #+liber-documentation
 "@version{2025-08-10}
  @argument[q]{a @sym{graphene:quad-t} instance}
  @argument[p0]{a @sym{graphene:point-t} instance for the first point}
  @argument[p1]{a @sym{graphene:point-t} instance for the second point}
  @argument[p2]{a @sym{graphene:point-t} instance for the third point}
  @argument[p3]{a @sym{graphene:point-t} instance for the fourth point}
  @return{The initialized @sym{graphene:quad-t} instance.}
  @begin{short}
    Initializes a quadrilateral with the given points.
  @end{short}
  @see-symbol{graphene:quad-t}
  @see-symbol{graphene:point-t}"
  (q (:pointer (:struct quad-t)))
  (p0 (:pointer (:struct point-t)))
  (p1 (:pointer (:struct point-t)))
  (p2 (:pointer (:struct point-t)))
  (p3 (:pointer (:struct point-t))))

(export 'quad-init)

;;; ----------------------------------------------------------------------------
;;; graphene_quad_init_from_rect
;;; ----------------------------------------------------------------------------

(cffi:defcfun ("graphene_quad_init_from_rect" quad-init-from-rect)
    (:pointer (:struct quad-t))
 #+liber-documentation
 "@version{2025-08-10}
  @argument[q]{a @sym{graphene:quad-t} instance to initialize}
  @argument[r]{a @sym{graphene:rect-t} instance}
  @return{The initialized @sym{graphene:quad-t} instance.}
  @begin{short}
    Initializes a quadrilateral using the four corners of the given rectangle.
  @end{short}
  @see-symbol{graphene:quad-t}
  @see-symbol{graphene:rect-t}"
  (q (:pointer (:struct quad-t)))
  (r (:pointer (:struct rect-t))))

(export 'quad-init-from-rect)

;;; ----------------------------------------------------------------------------
;;; graphene_quad_init_from_points
;;; ----------------------------------------------------------------------------

(defun quad-init-from-points (q values)
 #+liber-documentation
 "@version{2025-08-10}
  @argument[q]{a @sym{graphene:quad-t} instance to initialize}
  @argument[values]{a list of 4 @sym{graphene:point-t} instances}
  @return{The initialized @sym{graphene:quad-t} instance.}
  @short{Initializes a quadrilateral using a list of points.}
  @see-symbol{graphene:quad-t}
  @see-symbol{graphene:point-t}"
  (apply #'quad-init q values))

(export 'quad-init-from-points)

;;; ----------------------------------------------------------------------------
;;;graphene_quad_contains
;;; ----------------------------------------------------------------------------

(cffi:defcfun ("graphene_quad_contains" quad-contains) :bool
 #+liber-documentation
 "@version{2025-08-10}
  @argument[q]{a @sym{graphene:quad-t} instance}
  @argument[p]{a @sym{graphene:point-t} instance}
  @begin{return}
    @em{True} if the point is inside the @sym{graphene:quad-t} instance.
  @end{return}
  @short{Checks if the given quadrilateral contains the given point.}
  @see-symbol{graphene:quad-t}
  @see-symbol{graphene:point-t}"
  (q (:pointer (:struct quad-t)))
  (p (:pointer (:struct quad-t))))

(export 'quad-contains)

;;; ----------------------------------------------------------------------------
;;; graphene_quad_bounds
;;; ----------------------------------------------------------------------------

(defun quad-bounds (q result)
 #+liber-documentation
 "@version{2025-08-09}
  @argument[q]{a @sym{graphene:quad-t} instance}
  @argument[result]{a @sym{graphene:rect-t} instance}
  @return{The @sym{graphene:rect-t} instance for the bounding rectangle.}
  @short{Computes the bounding rectangle of the quadrilateral.}
  @see-symbol{graphene:quad-t}
  @see-symbol{graphene:rect-t}"
  (cffi:foreign-funcall "graphene_quad_bounds"
                        (:pointer (:struct quad-t)) q
                        (:pointer (:struct rect-t)) result
                        :void)
  result)

(export 'quad-bounds)

;;; ----------------------------------------------------------------------------
;;; graphene_quad_get_point
;;; ----------------------------------------------------------------------------

(cffi:defcfun ("graphene_quad_get_point" %quad-point)
    (:pointer (:struct point-t))
  (q (:pointer (:struct quad-t)))
  (i :int))

(defun quad-point (q index result)
 #+liber-documentation
 "@version{2025-08-09}
  @argument[q]{a @sym{graphene:quad-t} instance}
  @argument[index]{an integer for the index of the point to retrieve}
  @argument[result]{a @sym{graphene:point-t} instance}
  @return{The @sym{graphene:point-t} instance for the given @arg{index}.}
  @begin{short}
    Retrieves the point of a quadrilateral at the given index.
  @end{short}
  @begin{pre}
p0            p1
 + ---------- +
 |            |
 |            |
 |            |
 + ---------- +
p3            p2
  @end{pre}
  @see-symbol{graphene:quad-t}
  @see-symbol{graphene:point-t}"
  (point-init-from-point result (%quad-point q index)))

(export 'quad-point)

;;; --- End of file graphene.quad.lisp -----------------------------------------
