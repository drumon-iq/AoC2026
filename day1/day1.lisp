(defparameter *nums* (mapcar
		      (lambda (n) (parse-integer n ))
		      (uiop:read-file-lines "./day1-testinput.txt")))

(defparameter *count-n* (make-hash-table))

(defun populate-count-n ()
  (dolist (n *nums*)
  (if (equal nil (gethash n *count-n*))
      (setf (gethash n *count-n*) 1)
      (setf (gethash n *count-n*) (+ (gethash n *count-n*) 1)))))

(defun print-count-n ()
  (maphash (lambda (key val)
	     (format t "key: ~A, value: ~A~%" key val))
	   *count-n*))
