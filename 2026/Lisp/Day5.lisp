(ql:quickload '(:str :binding-arrows :hu.dwim.defclass-star :parseq :lparallel :alexandria))
(defpackage :advent (:use :cl :binding-arrows :hu.dwim.defclass-star))
(in-package :advent)
(declaim (optimize (speed 3) (safety 0) (debug 0) (compilation-speed 0) (space 0)))

(defun append-button (n)
  (lambda (input) (if (string= "0" input) n (str:concat input n))))
(parseq:defrule append-rule () (and "[" (frog:integer-rule) "]")
  (:function (lambda (&rest args) (append-button (write-to-string (nth 1 args))))))

(defun mul-button (n)
  (lambda (input) (write-to-string (* (parse-integer input) n))))
(parseq:defrule mul-rule () (and "[*" (frog:integer-rule) "]")
  (:function (lambda (&rest args) (mul-button (nth 1 args)))))

(defun div-button (n)
  (lambda (input) (write-to-string (floor (parse-integer input) n))))
(parseq:defrule div-rule () (and "[/" (frog:integer-rule) "]")
  (:function (lambda (&rest args) (div-button (nth 1 args)))))

(defun rep-button (from to)
  (lambda (input) (str:replace-all from to input)))
(parseq:defrule rep-rule () (and "[" (frog:integer-rule) "->" (frog:integer-rule) "]")
  (:function (lambda (&rest args) (rep-button (write-to-string (nth 1 args)) (write-to-string (nth 3 args))))))

(defun oct-button ()
  (lambda (input) (write-to-string (parse-integer input) :base 8)))
(parseq:defrule oct-rule () (and "[oct]")
  (:function (lambda (&rest _) (oct-button))))

(defun bksp-button ()
  (lambda (input) (let ((out (str:substring 0 -1 input)))
                    (if (str:blankp out) "0" out))))
(parseq:defrule bksp-rule () (and "[bksp]")
  (:function (lambda (&rest _) (bksp-button))))

(parseq:defrule rules () (+ (and (or append-rule mul-rule div-rule rep-rule oct-rule bksp-rule) (? " ")))
  (:flatten) (:function (lambda (&rest args) (remove-if #'stringp args))))

(defun part-1 (input) 
  (loop with seen = (serapeum:dict)
        with stack = (list (cons 0 "0"))
        with parsed = (parseq:parseq 'rules (str:trim input))
        while stack
        for (steps . state) = (pop stack)
        do (setf (gethash (parse-integer state) seen) t)
        if (< steps 3)
          do (dolist (rule parsed)
               (push (cons (1+ steps) (funcall rule state)) stack))
        finally (return (reduce #'+ (alexandria:hash-table-keys seen)))))

(part-1 (frog:get-advent-of-code-input 2026 5))

(defun part-2 (input) 
  (loop with seen = (serapeum:dict)
        with stack = (list (cons 0 "0"))
        with parsed = (parseq:parseq 'rules (str:trim input))
        while stack
        for (steps . state) = (pop stack)
        for state-int = (parse-integer state)
        if (and (<= (length state) 4) (not (gethash state-int seen)))
          do (setf (gethash state-int seen) t)
             (dolist (rule parsed)
               (push (cons (1+ steps) (funcall rule state)) stack))
        finally (return (reduce #'+ (alexandria:hash-table-keys seen)))))

(part-2 (frog:get-advent-of-code-input 2026 5))
