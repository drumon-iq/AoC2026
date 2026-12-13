(defparameter *nums* (sort (mapcar
		      (lambda (n) (parse-integer n ))
		      (uiop:read-file-lines "./day1-input.txt")) #'<))

(defparameter *count-n* (make-hash-table))
(defparameter *first* -999)
(defparameter *second* -999)
(defparameter *third* -999)

(defun populate-count-n ()
  (dolist (n *nums*)
  (if (equal nil (gethash n *count-n*))
      (setf (gethash n *count-n*) 1)
      (setf (gethash n *count-n*) (+ (gethash n *count-n*) 1)))))

(setf (gethash -999 *count-n*) -1)

(defun print-count-n ()
  (maphash (lambda (key val)
	     (format t "key: ~A, value: ~A~%" key val))
	   *count-n*))

(defun hash-to-list ()
  (loop :for k :being :the :hash-key
	:using (hash-value v) :of *count-n*
      :collect (list k v)))

(defun find-first ()
  (dolist (kv (hash-to-list))
    (when (> (nth 1 kv) (gethash *first* *count-n*)) (setf *first* (nth 0 kv)))))

(defun find-second ()
  (dolist (kv (hash-to-list))
    (when (and
	   (> (nth 1 kv) (gethash *second* *count-n*))
	   (/= (nth 0 kv) *first*))
	   (setf *second* (nth 0 kv)))))

(defun find-third ()
  (dolist (kv (hash-to-list))
    (when (and
	   (> (nth 1 kv) (gethash *third* *count-n*))
	   (/= (nth 0 kv) *first*)
	   (/= (nth 0 kv) *second*))
      	   (setf *third* (nth 0 kv)))))

(defun calculate-multiplication-values ()
  (find-first)
  (find-second)
  (find-third)
  (* *first* *second* *third*))

(defun show-numbers ()
  (format t "1st: ~A is ~A~%2nd: ~A is ~A~%3rd: ~A is ~A~%" *first* (gethash *first* *count-n*)
	  *second* (gethash *second* *count-n*)
	  *third* (gethash *third* *count-n*)))
