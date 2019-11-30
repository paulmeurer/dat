;; -*- Mode: lisp; Syntax: ansi-common-lisp; Package: DATA-STRUCTURES; Base: 10 -*-
;;
;; Copyright (c) 2014, Paul Meurer, Uni Research AS; University of Bergen
;; http://www.computing.uni.no/units/clu
;; http://clarino.uib.no
;; All rights reserved.
;; 
;; Redistribution and use in source and binary forms, with or without
;; modification, are permitted provided that the following conditions are met:
;;     * Redistributions of source code must retain the above copyright
;;       notice, this list of conditions and the following disclaimer.
;;     * Redistributions in binary form must reproduce the above copyright
;;       notice, this list of conditions and the following disclaimer in the
;;       documentation and/or other materials provided with the distribution.
;;     * Neither the name of Uni Research AS or University of Bergen nor the
;;       names of its contributors may be used to endorse or promote products
;;       derived from this software without specific prior written permission.
;; 
;; THIS SOFTWARE IS PROVIDED BY THE COPYRIGHT HOLDERS AND CONTRIBUTORS "AS IS" AND
;; ANY EXPRESS OR IMPLIED WARRANTIES, INCLUDING, BUT NOT LIMITED TO, THE IMPLIED
;; WARRANTIES OF MERCHANTABILITY AND FITNESS FOR A PARTICULAR PURPOSE ARE
;; DISCLAIMED. IN NO EVENT SHALL UNI RESEARCH AS OR THE UNIVERSITY OF BERGEN BE LIABLE
;; FOR ANY DIRECT, INDIRECT, INCIDENTAL, SPECIAL, EXEMPLARY, OR CONSEQUENTIAL DAMAGES
;; (INCLUDING, BUT NOT LIMITED TO, PROCUREMENT OF SUBSTITUTE GOODS OR SERVICES;
;; LOSS OF USE, DATA, OR PROFITS; OR BUSINESS INTERRUPTION) HOWEVER CAUSED AND
;; ON ANY THEORY OF LIABILITY, WHETHER IN CONTRACT, STRICT LIABILITY, OR TORT
;; (INCLUDING NEGLIGENCE OR OTHERWISE) ARISING IN ANY WAY OUT OF THE USE OF THIS
;; SOFTWARE, EVEN IF ADVISED OF THE POSSIBILITY OF SUCH DAMAGE.

;;-------------------------------------------------------------------------------------
;; TO DO: merge code with string-net
;;-------------------------------------------------------------------------------------

(in-package :dat)

(defun make-tree-set ()
  (list 0))

(defun insert-char (char-node node)
  (let ((char (car char-node)))
    (labels ((insert (branch)
               (cond ((null (cdr branch))
                      (setf (cdr branch) (list char-node)))
                     ((null (cadr branch))
                      (insert (cdr branch)))
                     ((char< (caadr branch) char)
                      (insert (cdr branch)))
                     (t
                      (push char-node (cdr branch))))))
      (insert node))))

#+under-construction
(defun insert-char-pair (char-node node)
  (let ((char-or-pair (car char-node)))
    (labels ((insert (branch)
               (cond ((null (cdr branch))
                      (setf (cdr branch) (list char-node)))
                     ((null (cadr branch))
                      (insert (cdr branch)))
                     ((char< (caadr branch) char)
                      (insert (cdr branch)))
                     (t
                      (push char-node (cdr branch))))))
      (insert node))))

(defmethod add-string ((tree list) string)
  "adds a string to a string tree"
  (let ((length (length string)))
    (labels ((add-char (pos node)
               (declare (fixnum pos))
               (if (= pos length)
                 (unless (member nil (cdr node))
                   (push nil (cdr node)) ; end marker
                   (incf (car tree)))
                 (let* ((char (char string pos))
                        (sub-node (find char (cdr node) :key #'car))) 
                   (cond ((null sub-node)
                          (let ((new-node (list char)))
                            (insert-char new-node node)
                            #+non-ordered
                            (push new-node (cdr node))
                            (add-char (the fixnum (1+ pos)) new-node)))
                         (t
                          (add-char (the fixnum (1+ pos)) sub-node)))))))
      (add-char 0 tree)
      ;;(setf list-tree (cdr ltree))
      string)))

;; TODO: model along string-tree-get/put
(defmethod add-string-pair ((tree list) upper lower)
  "adds a string pair (upper, lower) to a string pair tree"
  (let* ((u-length (length upper))
	 (l-length (length lower))
	 (length (max u-length l-length)))
    (labels ((add-char-pair (pos node)
               (declare (fixnum pos))
               (if (= pos length)
                 (unless (find :val (cdr node) :key #'car)
                   (push (list :val) (cdr node)) ; end marker
                   (incf (car tree)))
                 (let* ((u-char (when (< pos u-length) (char upper pos)))
			(l-char (when (< pos l-length) (char lower pos)))
			(pair (if (eq u-char l-char) u-char (cons u-char l-char)))
                        (sub-node (find pair (cdr node) :key #'car :test #'equal))) 
                   (cond ((null sub-node)
                          (let ((new-node (list pair)))
                            ;;(insert-char new-node node)
                            (push new-node (cdr node))
                            (add-char-pair (the fixnum (1+ pos)) new-node)))
                         (t
                          (add-char-pair (the fixnum (1+ pos)) sub-node)))))))
      (add-char-pair 0 tree)
      ;;(setf list-tree (cdr ltree))
      (values upper lower))))

#+test
(let ((tree (make-string-tree)))
  (add-string-pair tree "taga" "fifi")
  (add-string-pair tree "taga" "tufi")
  (add-string-pair tree "taga" "tufi")
  (add-string-pair tree "titi" "titi")
  (print tree))

(defmethod add-symbol-pairs ((tree list) upper lower)
  "adds a symbol pair (upper, lower) to a string pair tree. upper and lower are vectors of chars or strings"
  (let* ((u-length (length upper))
	 (l-length (length lower))
	 (length (max u-length l-length)))
    (labels ((add-symbol-pair (pos node)
               (declare (fixnum pos))
               (if (= pos length)
                 (unless (find :val (cdr node) :key #'car)
                   (push (list :val) (cdr node)) ; end marker
                   (incf (car tree)))
                 (let* ((u-char (when (< pos u-length) (aref upper pos)))
			(l-char (when (< pos l-length) (aref lower pos)))
			(pair (if (eq u-char l-char) u-char (cons u-char l-char)))
                        (sub-node (find pair (cdr node) :key #'car :test #'equal))) 
                   (cond ((null sub-node)
                          (let ((new-node (list pair)))
                            (push new-node (cdr node))
                            (add-symbol-pair (the fixnum (1+ pos)) new-node)))
                         (t
                          (add-symbol-pair (the fixnum (1+ pos)) sub-node)))))))
      (add-symbol-pair 0 tree)
      ;;(setf list-tree (cdr ltree))
      (values upper lower))))

#+test
(let ((tree (make-string-tree)))
  (add-symbol-pairs tree #("fi" "fi") "taga")
  (add-symbol-pairs tree "taga" #("fi" "fi"))
  (add-symbol-pairs tree "taga" "tufi")
  (add-symbol-pairs tree "taga" "tufi")
  (add-symbol-pairs tree "titi" "titi")
  (print tree))


(defun copy-tree-set (tree-set)
  (copy-tree tree-set))

(defun tree-set-length (tree-set)
  (car tree-set))

;; compares two tree-sets
(defun tree-set< (tree1 tree2)
  (labels ((walk (node1 node2)
             (if (or (numberp (car node1))
                     (eq (car node1) (car node2)))
               (mapc #'walk (cdr node1) (cdr node2))
               (return-from tree-set<
                 (cond ((null node1)
                        t)
                       ((null node2)
                        nil)
                       (t
                        (char< (car node1) (car node2))))))))
    (walk tree1 tree2)
    :equal))

#+test
(do-tree-set (string '(4
   (#\d
    (#\e
     (#\e
      (#\p (#\- (#\s (#\e (#\a (#\t (#\e (#\d nil)))))))
       (#\s (#\e (#\t nil)))))))
   (#\n (#\e (#\e (#\d (#\f (#\u (#\l nil)))))))
   (#\s (#\t (#\e (#\r (#\n nil)))))))
  (print string))

#+test
(tree-sets-intersect-p
 '(4 (#\d (#\e (#\e (#\p nil)))) (#\f (#\u (#\l (#\l nil))))
   (#\p (#\r (#\o (#\f (#\o (#\u (#\n (#\d nil))))))))
   (#\t (#\h (#\o (#\r (#\o (#\u (#\g (#\h nil)))))))))
 '(4
   (#\d
    (#\e
     (#\e
      (#\p (#\- (#\s (#\e (#\a (#\t (#\e (#\d nil)))))))
       (#\s (#\e (#\t nil)))))))
   (#\n (#\e (#\e (#\d (#\f (#\u (#\l nil)))))))
   (#\s (#\t (#\e (#\r (#\n nil)))))))

#+test
(tree-set<
 '(4 (#\d (#\e (#\e (#\p nil)))) (#\f (#\u (#\l (#\l nil))))
   (#\p (#\r (#\o (#\f (#\o (#\u (#\n (#\d nil))))))))
   (#\t (#\h (#\o (#\r (#\o (#\u (#\g (#\h nil)))))))))
 '(4
   (#\d
    (#\e
     (#\e
      (#\p (#\- (#\s (#\e (#\a (#\t (#\e (#\d nil)))))))
       (#\s (#\e (#\t nil)))))))
   (#\n (#\e (#\e (#\d (#\f (#\u (#\l nil)))))))
   (#\s (#\t (#\e (#\r (#\n nil)))))))

(defun string-in-tree-p (tree string &optional (start 0))
  (let ((length (length string)))
    (labels ((find-string (pos node)
               (declare (fixnum pos))
               (if (= pos length)
                 (when (member nil (cdr node))
                   (return-from string-in-tree-p t))
                 (let* ((char (char string pos))
                        (sub-node (find char (cdr node) :key #'car))) 
                   (cond ((null sub-node)
                          (return-from string-in-tree-p nil))
                         (t
                          (find-string (the fixnum (1+ pos)) sub-node)))))))
      (find-string start tree)
      nil)))

(defmacro do-tree-set ((string tree-set) &body body)
  (let ((node (gensym)))
    `(let ((,string (make-array 0 :element-type #-mcl 'character #+mcl 'base-character
                                :adjustable t :fill-pointer t)))
       ;;(declare (,string string))
       (labels ((walk (,node)
                  (cond ((null ,node)
                         (let ((,string (copy-seq ,string)))
                           ,@body))
                        (t
                         (vector-push-extend (car ,node) ,string)
                         (mapc #'walk (cdr ,node))
                         (decf (fill-pointer ,string))))))
         (mapc #'walk (cdr ,tree-set)))
       nil)))

(defun %minimal-nodes (node-list)
  (loop with min-node = nil
        for nodes on node-list
        do (cond ((null (car nodes))
                  (loop for nodes on node-list
                        when (null (car nodes))
                        do (setf (car nodes) t))
                  (return nil))
                 ((eq (car nodes) t)
                  nil)
                 ((null min-node)
                  (setf min-node nodes))
                 ((char< (caar nodes) (caar min-node))
                  (setf min-node nodes))
                 (t
                  nil))
        finally
        (return (cond ((null min-node)
                       t)
                      ((null (car min-node))
                       nil)
                      (t
                       (let ((char (caar min-node)))
                         (loop for nodes on node-list
                               when (and (not (eq (car nodes) t))
                                         (eq (caar nodes) char))
                               collect (prog1 (car nodes)
                                         (setf (car nodes) t)))))))))

;; walk the set union ; (somewhat clumsy)
(defmacro do-tree-sets ((string tree-sets) &body body)
  (let ((nodes (gensym))
        (minimal-nodes (gensym))
        (node (gensym)))
    `(let ((,string (make-array 0 :element-type #-mcl 'character #+mcl 'base-character
                                :adjustable t :fill-pointer t)))
       (declare (string string))
       (labels ((walk (,nodes)
                  (let ((,minimal-nodes (%minimal-nodes ,nodes)))
                    (cond ((eq ,minimal-nodes t)
                           nil)
                          ((null ,minimal-nodes)
                           (let ((,string (copy-seq ,string)))
                             ,@body)
                           (walk ,nodes))
                          (t
                           (vector-push-extend (caar ,minimal-nodes) ,string)
                           (walk (collecting
                                   (dolist (,node ,minimal-nodes)
                                     (dolist (,node (cdr ,node))
                                       (collect ,node)))))
                           (decf (fill-pointer ,string))
                           (walk ,nodes))))))
         (walk (collecting
                 (dolist (,node ,tree-sets)
                   (dolist (,node (cdr ,node))
                     (collect ,node))))))
       nil)))

#+alternative
(defun tree-set-intersection (tree1 tree2)
  (let ((intersection (make-tree-set)))
    (labels ((walk (branch1 branch2)
               (collecting
                 (dolist (node1 branch1)
                   (dolist (node2 branch2)
                     (cond ((and (null node1) (null node2))
                            (collect nil)
                            (incf (car intersection)))
                           ((eq (car node1) (car node2))
                            (let ((branch (walk (cdr node1) (cdr node2))))
                              (when branch
                                (collect (cons (car node1) branch)))))
                           (t
                            nil)))))))
      (setf (cdr intersection)
            (walk (cdr tree1) (cdr tree2)))
      intersection)))

;; still better
(defun tree-set-intersection (tree1 tree2)
  (let ((intersection (make-tree-set)))
    (labels ((walk (branch1 branch2)
               (collecting
                 (loop
                   (cond ((or (null branch1) (null branch2))
                          (return))
                         ((and (null (car branch1)) (null (car branch2)))
                          (collect nil)
                          (setf branch1 (cdr branch1)
                                branch2 (cdr branch2))
                          (incf (car intersection)))
                         ((null (car branch1))
                          (setf branch1 (cdr branch1)))
                         ((null (car branch2))
                          (setf branch2 (cdr branch2)))
                         ((char= (caar branch1) (caar branch2))
                          (let ((branch (walk (cdar branch1) (cdar branch2))))
                            (when branch
                              (collect (cons (caar branch1) branch))))
                          (setf branch1 (cdr branch1)
                                branch2 (cdr branch2)))
                         ((char< (caar branch1) (caar branch2))
                          (setf branch1 (cdr branch1)))
                         ((char> (caar branch1) (caar branch2))
                          (setf branch2 (cdr branch2)))
                         (t (error "Haha")))))))
      (setf (cdr intersection)
            (walk (cdr tree1) (cdr tree2)))
      intersection)))

(defun tree-sets-intersect-p (tree1 tree2)
  (labels ((walk (branch1 branch2)
             (loop
               (cond ((or (null branch1) (null branch2))
                      (return))
                     ((and (null (car branch1)) (null (car branch2)))
                      (return-from tree-sets-intersect-p t))
                     ((null (car branch1))
                      (setf branch1 (cdr branch1)))
                     ((null (car branch2))
                      (setf branch2 (cdr branch2)))
                     ((char= (caar branch1) (caar branch2))
                      (walk (cdar branch1) (cdar branch2))
                      (setf branch1 (cdr branch1)
                            branch2 (cdr branch2)))
                     ((char< (caar branch1) (caar branch2))
                      (setf branch1 (cdr branch1)))
                     (t
                      (setf branch2 (cdr branch2)))))))
    (walk (cdr tree1) (cdr tree2))
    nil))

#+alternative
(defun tree-sets-intersect-p (tree1 tree2)
  (labels ((walk (branch1 branch2)
             (dolist (node1 branch1)
               (dolist (node2 branch2)
                 (cond ((and (null node1) (null node2))
                        (return-from tree-sets-intersect-p t))
                       ((eq (car node1) (car node2))
                        (walk (cdr node1) (cdr node2)))
                       (t
                        nil))))))
    (walk (cdr tree1) (cdr tree2)))
    nil)

#+test
(let ((tree1 (make-tree-set))
      (tree2 (make-tree-set)))
  (add-string tree1 "")
  (add-string tree1 "aadf")
  (add-string tree2 "aadf")
  (add-string tree1 "asdf")
  (add-string tree2 "asef")
  (add-string tree1 "assf")
  (add-string tree1 "ssf")
  (add-string tree1 "assf")
  (add-string tree2 "assf")
  (add-string tree2 "assf")
  (add-string tree1 "assff")
  (add-string tree2 "assff")
  (tree-set< tree1 tree1)
  (string-in-tree-p tree2 "asef")
  ;;(do-tree-set (string tree1) (print string))
  ;;(do-tree-sets (string (list tree1 tree2)) (print string))
  (do-tree-set (string (print (tree-set-intersection tree1 tree2))) (print string))
  (tree-sets-intersect-p tree1 tree2))

;; tree-set implementation of string-sets

(defun make-string-set (&optional strings)
  (let ((ts (make-tree-set)))
    (dolist (str strings)
      (add-string ts str))
    ts))

(defun copy-string-set (string-set)
  (copy-tree-set string-set))

(defun string-set-length (string-set)
  (tree-set-length string-set))

(defun string-set< (i1 i2)
  (tree-set< i1 i2))

#+test
(defun string-set< (i1 i2)
  (do-tree-set (string1 i1)
    (do-tree-set (string2 i2)
      (let ((order (funcall #'string-order-fn string1 string2)))
        (unless (eq order :equal)
          (return-from string-set< order)))))
  :equal)

(defun string-in-set-p (string string-set)
  (string-in-tree-p string-set string))

(defun add-string-to-set (string string-set)
  (add-string string-set string))

(defmacro do-string-set ((string-var string-set) &body body)
  `(do-tree-set (,string-var ,string-set)
     ,@body))

(defmacro do-string-sets ((string-var string-sets) &body body)
  `(do-tree-sets (,string-var ,string-sets)
     ,@body))

;; nondestructive
(defun string-set-intersection (i1 i2)
  (tree-set-intersection i1 i2))

(defun string-sets-intersect-p (i1 i2)
  (tree-sets-intersect-p i1 i2))

#+test
(let* ((strings1 '("asdf" "sdflkj" "werlkjer"  "sdkjf"))
       (strings2 '("asdf" "ert" "lkjasdflkaj" "dskfj" "sdkjf"))
       (tree1 (make-string-set strings1))
       (tree2 (make-string-set strings2)))
  (do-tree-set (string tree1) (print string))
  (print "-")
  (do-tree-set (string tree2) (print string))
  (print "-")
  (do-tree-set (string (tree-set-intersection tree1 tree2))
    (print string)))

;;; string trees

(defun make-string-tree ()
  (list 0))

(defun insert-string-tree-char (char-node node &optional char-sort-fn)
  (let ((char (car char-node)))
    (labels ((insert (branch)
               (cond ((null (cdr branch))
                      (setf (cdr branch) (list char-node)))
                     ((eq :val (caadr branch))
                      (insert (cdr branch)))
                     ((and (null char-sort-fn)
			   (char< (caadr branch) char))
                      (insert (cdr branch)))
		     ((and char-sort-fn
			   (funcall char-sort-fn (caadr branch) char))
                      (insert (cdr branch)))
                     (t
                      (push char-node (cdr branch))))))
      (insert node))))

;; When match is total, returns value (content of value-cell) and T as second value.
;; When match is partial, returns the following 5 values:
;;  default
;;  NIL
;;  matching string end
;;  subtree
;;  matching value (content of value-cell in subtree)
(defun string-tree-get (tree string &optional default (start 0) (end (length string)) char-sort-fn)
  (declare (ignore char-sort-fn))
  (labels ((find-string (pos node)
	     (declare (fixnum pos end))
	     (if (= pos end)
		 (let ((value-cell (find :val (cdr node) :key #'car)))
		   (return-from string-tree-get
		     (values (or (cdr value-cell) default) (not (not value-cell)) pos)))
	       (let* ((char (char string pos))
		      (sub-node (find char (cdr node) :key #'car))) 
		 (cond ((null sub-node)
			(return-from string-tree-get
			  (values default nil pos (cdr node)
				  (cdr (find :val (cdr node) :key #'car)))))
		       (t
			(find-string (the fixnum (1+ pos)) sub-node)))))))
    (find-string start tree)
    default))

(defun string-tree-put (tree string value &optional default (start 0) (end (length string))
					    char-sort-fn)
  (declare (optimize (speed 3) (safety 1))
	   (string string))
  (labels ((add-char (pos node)
	     (declare (fixnum pos end))
	     (if (= pos end)
		 (let ((val-cell (find :val (cdr node) :key #'car)))
		   (unless val-cell
		     (incf (car tree))
		     (setf val-cell (cons :val default))
		     (push val-cell (cdr node)))
		   (setf (cdr val-cell) value))
	       (let* ((char (char string pos))
		      (sub-node (find char (cdr node) :key #'car))) 
		 (cond ((null sub-node)
			(let ((new-node (list char)))
			  (insert-string-tree-char new-node node char-sort-fn)
			  #+non-ordered(push new-node (cdr node))
			  (add-char (the fixnum (1+ pos)) new-node)))
		       (t
			(add-char (the fixnum (1+ pos)) sub-node)))))))
    (add-char start tree)
    ;;(setf list-tree (cdr ltree))
    ;; string ;; wrong!
    value))

(defsetf string-tree-get (tree string &optional default start end char-sort-fn) (value)
  `(string-tree-put ,tree ,string ,value
		    ,default (or ,start 0) (or ,end (length ,string)) ,char-sort-fn))

#+test
(defun string-tree-get-nth (tree string n)
  (labels ((find-nth-value (pos node n)
	     ;;(declare (fixnum pos n end))
	     (if (= pos end)
		 (let ((value-cell (find :val (cdr node) :key #'car)))
		   (return-from string-tree-get
		     (values (or (cdr value-cell) default) (not (not value-cell)) pos)))
	       (let* ((char (char string pos))
		      (sub-node (find char (cdr node) :key #'car))) 
		 (cond ((null sub-node)
			(return-from string-tree-get (values default nil pos (cdr node))))
		       (t
			(find-string (the fixnum (1+ pos)) sub-node)))))))
    (find-nth-value 0 tree n)
    default))

;; rename to separator!
(defconstant +divider+ #\¦)

(defun string-tree-get-list (tree string-list &optional default (divider +divider+))
  (labels ((find-string (pos list node &optional nextp)
	     (declare (fixnum pos))
	     (cond ((null list) ;; (= pos end)
		    (let ((value-cell (find :val (cdr node) :key #'car)))
		      (return-from string-tree-get-list
			(values (or (cdr value-cell) default) (not (not value-cell))))))
		   ((and (not nextp) (integerp (car list))) ;; (< pos (length (car list)))
		    (let* ((n (car list))
			   (sub-node (find n (cdr node) :key #'car))) 
		      (cond ((null sub-node)
			     (return-from string-tree-get-list default))
			    (t
			     (find-string 0 list sub-node t)))))
		   ((and (not nextp) (< pos (length (car list))))
		    (let* ((char (char (car list) pos))
			   (sub-node (find char (cdr node) :key #'car))) 
		      (cond ((null sub-node)
			     (return-from string-tree-get-list default))
			    (t
			     (find-string (the fixnum (1+ pos)) list sub-node)))))
		   ((cdr list)
		    (let ((sub-node (find divider (cdr node) :key #'car))) 
		      (cond ((null sub-node)
			     (return-from string-tree-get-list default))
			    (t
			     (find-string 0 (cdr list) sub-node)))))
		   (t
		    (find-string 0 () node)))))
    (find-string 0 string-list tree)
    default))

(defun insert-string-tree-char-or-number (val-node node &optional char-sort-fn)
  (let ((val (car val-node))) ;; val is either character or number
    (labels ((val< (val1 val2)
	       (cond ((and (not char-sort-fn) (characterp val1) (characterp val2))
		      (char< val1 val2))
		     ((and char-sort-fn (characterp val1) (characterp val2))
		      (funcall char-sort-fn val1 val2))
		     ((characterp val1)
		      t)
		     ((characterp val2)
		      nil)
		     (t
		      (< val1 val2))))
	     (insert (branch)
	       (cond ((null (cdr branch))
		      (setf (cdr branch) (list val-node)))
		     ((eq :val (caadr branch))
		      (insert (cdr branch)))
		     ((val< (caadr branch) val)
		      (insert (cdr branch)))
		     (t
		      (push val-node (cdr branch))))))
      (insert node))))

;; value may be string or int
(defun string-tree-put-list (tree string-list value &optional default (divider +divider+) char-sort-fn)
  ;;(declare (optimize (speed 3) (safety 1)))
  (labels ((add-char (pos list node &optional nextp)
	     (declare (fixnum pos))
	     (cond ((null list)
		    (let ((val-cell (find :val (cdr node) :key #'car)))
		      (unless val-cell
			(incf (car tree))
			(setf val-cell (cons :val default))
			(push val-cell (cdr node)))
		      (setf (cdr val-cell) value)))
		   ((and (not nextp) (integerp (car list)))
		    (let* ((char (car list))
			   (sub-node (find char (cdr node) :key #'car))) 
		      (cond ((null sub-node)
			     (let ((new-node (list char)))
			       (insert-string-tree-char-or-number new-node node char-sort-fn)
			       (add-char 0 list new-node t)))
			    (t
			     (add-char 0 list sub-node t)))))
		   ((and (not nextp) (< pos (length (car list))))
		    (let* ((char (char (car list) pos))
			   (sub-node (find char (cdr node) :key #'car))) 
		      (cond ((null sub-node)
			     (let ((new-node (list char)))
			       (insert-string-tree-char-or-number new-node node char-sort-fn)
			       #+non-ordered(push new-node (cdr node))
			       (add-char (the fixnum (1+ pos)) list new-node)))
			    (t
			     (add-char (the fixnum (1+ pos)) list sub-node)))))
		   ((cdr list)
		    (let* ((sub-node (find divider (cdr node) :key #'car))) 
		      (cond ((null sub-node)
			     (let ((new-node (list divider)))
			       (insert-string-tree-char-or-number new-node node char-sort-fn)
			       #+non-ordered(push new-node (cdr node))
			       (add-char 0 (cdr list) new-node)))
			    (t
			     (add-char 0 (cdr list) sub-node)))))
		   (t
		    (add-char 0 () node)))))
    (add-char 0 string-list tree)
    ;; string-list ;; wrong!!
    value))

#+test
(let ((string-tree (make-string-tree)))
  (string-tree-put-list string-tree '("a" 3 5) 1)
  (string-tree-put-list string-tree '("a" 3 6) 2)
  (string-tree-put-list string-tree '("a" "b" 5 "gaga") 3)
  (print string-tree))

#+orig
(defun string-tree-put-list (tree string-list value &optional default (divider +divider+))
  (declare (optimize (speed 3) (safety 1))
	   (string value))
  (labels ((add-char (pos list node)
	     (declare (fixnum pos))
	     (cond ((null list)
		    (let ((val-cell (find :val (cdr node) :key #'car)))
		      (unless val-cell
			(incf (car tree))
			(setf val-cell (cons :val default))
			(push val-cell (cdr node)))
		      (setf (cdr val-cell) value)))
		   ((< pos (length (car list)))
		    (let* ((char (char (car list) pos))
			   (sub-node (find char (cdr node) :key #'car))) 
		      (cond ((null sub-node)
			     (let ((new-node (list char)))
			       (insert-string-tree-char new-node node)
			       #+non-ordered(push new-node (cdr node))
			       (add-char (the fixnum (1+ pos)) list new-node)))
			    (t
			     (add-char (the fixnum (1+ pos)) list sub-node)))))
		   ((cdr list)
		    (let* ((sub-node (find divider (cdr node) :key #'car))) 
		      (cond ((null sub-node)
			     (let ((new-node (list divider)))
			       (insert-string-tree-char new-node node)
			       #+non-ordered(push new-node (cdr node))
			       (add-char 0 (cdr list) new-node)))
			    (t
			     (add-char 0 (cdr list) sub-node)))))
		   (t
		    (add-char 0 () node)))))
    (add-char 0 string-list tree)
    ;; string-list ;; wrong!!
    value))

(defsetf string-tree-get-list (tree string &optional default divider char-sort-fn) (value)
  `(string-tree-put-list ,tree ,string ,value ,default (or ,divider +divider+) ,char-sort-fn))

;; removes a key (STRING) value pair, if STRICT-P is t, or
;; the subtree starting with STRING, if STRICT-P is nil
(defun string-tree-remove (tree string &optional (strict-p t))
  (declare (optimize (speed 3) (safety 1))
	   ;;(ignore strict-p)
	   (string string))
  (when (string= string "") ;; remove everything
    (setf (cdr tree) nil
	  (car tree) 0)
    (return-from string-tree-remove tree))
  (let ((start 0)
	(end (length string))
	(count 0))
    (labels ((count-leaves (branch)
	       (if (eq (car branch) :val)
		   (incf count)
		 (mapc #'count-leaves (cdr branch))))
	     (remove-char (pos node)
	       (declare (fixnum pos end))
	       (if (= pos end)
		   (let ((val-cell (find :val (cdr node) :key #'car)))
		     (cond ((not strict-p)
			    (count-leaves node)
			    (decf (car tree) count)
			    t)
			   (val-cell
			    (decf (car tree))
			    (setf (cdr node)
			      (delete val-cell (cdr node)))
			    (not (cdr node)))
			   (t
			    nil)))
		 (let* ((char (char string pos))
			(sub-node (find char (cdr node) :key #'car))) 
		   (cond ((null sub-node)
			  nil)
			 ((remove-char (the fixnum (1+ pos)) sub-node)
			  (setf (cdr node) (delete sub-node (cdr node)))
			  (not (cdr node)))
			 (t
			  nil))))))
      (remove-char start tree)
      tree)))

(defmacro do-string-tree ((string value tree-set &key prefix (end-marker :val)) &body body)
  (let ((node (gensym))
	(prefix-length (gensym)))
    `(let ((,string (make-array 0 :element-type #-mcl 'character #+mcl 'base-character
                                :adjustable t :fill-pointer t))
	   (,prefix-length (when ,prefix (length ,prefix))))
       (declare (string ,string) (ignorable ,prefix-length))
       (labels ((walk (,node)
                  (cond ((eq (car ,node) ,end-marker)
                         (let ((,string (copy-seq ,string))
			       (,value (if (eq ,end-marker :val)
					   (cdr ,node)
					   ,node)))
			   (declare (ignorable ,string ,value))
			   ,@body))
			((and ,prefix
			      (> ,prefix-length (fill-pointer ,string))
			      (char/= (car ,node) (char ,prefix (fill-pointer ,string))))
			 nil)
                        (t
                         (vector-push-extend (car ,node) ,string)
                         (mapc #'walk (cdr ,node))
                         (decf (fill-pointer ,string))))))
         (mapc #'walk (if t;;(numberp (car ,tree-set))
			  (cdr ,tree-set)
			  ,tree-set)))
       nil)))

;; interates over the values only
(defmacro do-string-tree-values ((value tree-set &key prefix (end-marker :val)) &body body)
  (with-gensyms (node prefix-length string)
    `(let ((,string (make-array 0 :adjustable t :fill-pointer t))
	   (,prefix-length (when ,prefix (length ,prefix))))
       (declare ;; (string ,string) ;; is not base-string!
		(ignorable ,prefix-length))
       (labels ((walk (,node)
                  (cond ((eq (car ,node) ,end-marker)
                         (let ((,value (if (eq ,end-marker :val)
					   (cdr ,node)
					   ,node)))
			   ,@body))
			((and ,prefix
			      (> ,prefix-length (fill-pointer ,string))
			      (not (eq (car ,node) (char ,prefix (fill-pointer ,string)))))
			 nil)
                        (t
                         (vector-push-extend (car ,node) ,string)
                         (mapc #'walk (cdr ,node))
                         (decf (fill-pointer ,string))))))
         (mapc #'walk (if t;;(numberp (car ,tree-set))
			  (cdr ,tree-set)
			  ,tree-set)))
       nil)))

;; used to read out one position of a homogeneous string-list-tree, either string or integer
(defmacro do-string-list-tree ((elt value tree-set &key prefix (end-marker :val)) &body body)
  (with-gensyms (node prefix-length n string)
    `(let ((,string (make-array 0 :element-type #-mcl 'character #+mcl 'base-character
                                :adjustable t :fill-pointer t))
	   (,n nil)
	   (,prefix-length (when ,prefix (length ,prefix))))
       (declare (string ,string))
       (labels ((walk (,node)
                  (cond ((eq (car ,node) ,end-marker)
                         (let ((,elt (or ,n (copy-seq ,string)))
			       (,value (if (eq ,end-marker :val)
					   (cdr ,node)
					   ,node)))
			   ,@body))
			((and ,prefix
			      (> ,prefix-length (fill-pointer ,string))
			      (not (eq (car ,node) (char ,prefix (fill-pointer ,string)))))
			 nil)
			((integerp (car ,node))
			 (setf ,n (car ,node))
			 (mapc #'walk (cdr ,node)))
                        (t
			 ;;(debug (fill-pointer ,string))
                         (vector-push-extend (car ,node) ,string)
			 ;;(print ,string)
                         (mapc #'walk (cdr ,node))
                         (decf (fill-pointer ,string))))))
         (mapc #'walk (if t;;(numberp (car ,tree-set))
			  (cdr ,tree-set)
			  ,tree-set)))
       nil)))

(defmacro do-string-pair-tree ((upper lower value tree-set &key (end-marker :val)) &body body)
  (with-gensyms (node u l)
    `(let ((,upper (make-array 0 :element-type #-mcl 'character #+mcl 'base-character
			       :adjustable t :fill-pointer t))
	   (,lower (make-array 0 :element-type #-mcl 'character #+mcl 'base-character
			       :adjustable t :fill-pointer t)))
       (declare (string ,upper ,lower))
       (labels ((walk (,node ,u ,l)
		  ;;(print ,node)
                  (cond ((eq (car ,node) ,end-marker)
                         (let ((,upper (copy-seq ,upper))
			       (,lower (copy-seq ,lower))
			       (,value (if (eq ,end-marker :val)
					   (cdr ,node)
					   ,node)))
			   ,@body))
			((consp (car ,node))
			 (if (caar ,node)
			     (vector-push-extend (caar ,node) ,upper)
			     (incf ,u))
			 (if (cdar ,node)
			     (vector-push-extend (cdar ,node) ,lower)
			     (incf ,l))
			 (mapc (lambda (node)
				 (walk node ,u ,l))
			       (cdr ,node))
                         (when (zerop ,u) (decf (fill-pointer ,upper)))
			 (when (zerop ,l) (decf (fill-pointer ,lower))))
                        (t
                         (vector-push-extend (car ,node) ,upper)
                         (vector-push-extend (car ,node) ,lower)
                         (mapc (lambda (node) (walk node ,u ,l)) (cdr ,node))
                         (decf (fill-pointer ,upper))
			 (decf (fill-pointer ,lower))))))
         (mapc (lambda (node) (walk node 0 0)) (cdr ,tree-set)))
       nil)))

(defmacro do-symbol-pairs-tree ((upper lower value tree-set &key (end-marker :val)) &body body)
  (with-gensyms (node u l)
    `(let ((,upper (make-array 0 :adjustable t :fill-pointer t))
	   (,lower (make-array 0 :adjustable t :fill-pointer t)))
       (declare (string ,upper ,lower))
       (labels ((walk (,node ,u ,l)
		  ;;(print ,node)
                  (cond ((eq (car ,node) ,end-marker)
                         (let ((,upper (copy-seq ,upper))
			       (,lower (copy-seq ,lower))
			       (,value (if (eq ,end-marker :val)
					   (cdr ,node)
					   ,node)))
			   ,@body))
			((consp (car ,node))
			 (if (caar ,node)
			     (vector-push-extend (caar ,node) ,upper)
			     (incf ,u))
			 (if (cdar ,node)
			     (vector-push-extend (cdar ,node) ,lower)
			     (incf ,l))
			 (mapc (lambda (node)
				 (walk node ,u ,l))
			       (cdr ,node))
                         (when (zerop ,u) (decf (fill-pointer ,upper)))
			 (when (zerop ,l) (decf (fill-pointer ,lower))))
                        (t
                         (vector-push-extend (car ,node) ,upper)
                         (vector-push-extend (car ,node) ,lower)
                         (mapc (lambda (node) (walk node ,u ,l)) (cdr ,node))
                         (decf (fill-pointer ,upper))
			 (decf (fill-pointer ,lower))))))
         (mapc (lambda (node) (walk node 0 0)) (cdr ,tree-set)))
       nil)))

#+test
(let ((tree (make-string-tree)))
  (add-string-pair tree "taga" "fifi")
  (add-string-pair tree "tagakk" "tufi")
  (add-string-pair tree "taga" "tufiff")
  (add-string-pair tree "titi" "titi")
  (print tree)
  (do-string-pair-tree (upper lower value tree)
    (print (list upper lower value))))

#+test
(let ((tree (make-string-tree)))
  (add-symbol-pairs tree #("fi" "fi") "taga")
  (add-symbol-pairs tree "taga" #("fi" "fi"))
  (add-symbol-pairs tree "taga" "tufi")
  (add-symbol-pairs tree "taga" "tufi")
  (add-symbol-pairs tree "titi" "titi")
  (print tree)
  (do-symbol-pairs-tree (upper lower value tree)
    (print (list upper lower value))))

#+test
(let ((tree (make-string-tree)))
  (add-string tree "fifi")
  (add-string tree "taga")
  (add-string tree "tufi")
  (add-string tree "titi")
  (print tree)
  (do-string-tree (upper value tree)
    (print upper)))

(defun string-tree-count (tree)
  (car tree))

(defun store-string-tree (tree file &optional (key-end-marker #\#))
  (with-open-file (stream file :direction :output :if-exists :supersede)
    (write-char key-end-marker stream)
    (terpri stream)
    (do-string-tree (string value tree)
      (write-string string stream)
      (write-char key-end-marker stream)
      (format stream "~a~%" value))))

(defun load-string-tree (file &optional tree)
 (let ((tree (or tree (make-string-tree))))
   (with-open-file (stream file)
     (let ((key-end-marker (char (read-line stream) 0)))
       (loop for line = (read-line stream nil nil)
	   while line
	   do (destructuring-bind (key value)
		  (split line key-end-marker)
		(setf (string-tree-get tree key) value)))))
   tree))

(defclass tree-table ()
  ((tree :initform (list 0) :initarg :tree :accessor tree)))

(defclass string-tree (tree-table) ())



;;; double-linked string trees

(defun make-linked-string-tree ()
  (list 0 nil))

#+ignore
(defun insert-linked-string-tree-char (char-node node)
  (print (list :char-node char-node :node node))
  (let ((char (car char-node)))
    (print char)
    (labels ((insert (branch)
               (cond ((null (cdr branch))
                      (setf (cdr branch) (list char-node)))
                     ((eq :val (caadr branch))
                      (insert (cdr branch)))
                     ((char< (caadr branch) char)
                      (insert (cdr branch)))
                     (t
                      (push char-node (cdr branch))))))
      (insert node))))

;; When match is total, returns value (content of value-cell) and T as second value.
;; When match is partial, returns default as value, NIL as second value and 
(defun linked-string-tree-get (tree string &optional default (start 0) (end (length string)))
  (labels ((find-string (pos node)
	     (declare (fixnum pos end))
	     (if (= pos end)
		 (let ((value-cell (find :val (cddr node) :key #'car)))
		   (return-from linked-string-tree-get
		     (values (or (cdr value-cell) default) (not (not value-cell)) pos)))
	       (let* ((char (char string pos))
		      (sub-node (find char (cddr node) :key #'car))) 
		 (cond ((null sub-node)
			(return-from linked-string-tree-get (values default nil pos (cddr node))))
		       (t
			(find-string (the fixnum (1+ pos)) sub-node)))))))
    (find-string start tree)
    default))

(defun linked-string-tree-put (tree string value &optional default (start 0) (end (length string)))
  #+ignore
  (declare (optimize (speed 3) (safety 1))
	   (string string))
  (let ((link nil))
    (labels ((add-char (pos node)
	       (declare (fixnum pos end))
	       (if (= pos end)
		   (let ((val-cell (find :val (cddr node) :key #'car)))	;; cdr **
		     (unless val-cell
		       (incf (car tree))
		       (setf val-cell (cons :val default))
		       (push val-cell (cddr node))) ;; cdr **
		     (setf (cdr val-cell) value link node))
		   (let* ((char (char string pos))
			  (sub-node (find char (cddr node) :key #'car))) ;; cdr **
		     (cond ((null sub-node)
			    (let ((new-node (list char node))) ;; (list char) ** node points back to parent
			      (insert-string-tree-char new-node (cdr node))
			      #+non-ordered(push new-node (cdr node))
			      (add-char (the fixnum (1+ pos)) new-node)))
			   (t
			    (add-char (the fixnum (1+ pos)) sub-node)))))))
      (add-char start tree)
      (values value (print (list :link link))))))

(defsetf linked-string-tree-get (tree string &optional default start end) (value)
  `(linked-string-tree-put ,tree ,string ,value ,default (or ,start 0) (or ,end (length ,string))))

#+under-construction
(defun link-string (link)
  (let ((str ()))
    (labels ((walk (link)
	       (when link
		 (push (car link) str)
		 (walk (cadr link)))))
      (walk link)
      str)))

#+test
(print (link-string *link*))

#+test
(defparameter *link* nil)

#+test
(print
 (let ((tree (make-linked-string-tree)))
   (linked-string-tree-put tree "aasdf" 2 nil 1 3)
   (incf (linked-string-tree-get tree "asdf" 0) 3)
   (linked-string-tree-put tree "agdf" 3)
   (setf *link* (nth-value 1 (linked-string-tree-put tree "arsdf" 5)))
   (linked-string-tree-get tree "asdf" 0)
   (incf (linked-string-tree-get tree "asdl" 4) 3)
   (incf (linked-string-tree-get tree "as" 4) 3)
   (print (string-tree-count tree))
   ;(do-string-tree (string value tree) (print (list string value)))
   ;(print (car (string-tree-remove tree "as" nil)))
   ;(do-string-tree (string value tree) (print (list string value)))
   tree))

#+test
(print
 (let ((tree (make-string-tree)))
   (string-tree-put tree "aasdf" 2 nil 1 3)
   (incf (string-tree-get tree "asdf" 0) 3)
   (string-tree-put tree "agdf" 3)
   (string-tree-put tree "arsdf" 5)
   (string-tree-get tree "asdf" 0)
   (incf (string-tree-get tree "asdl" 4) 3)
   (incf (string-tree-get tree "as" 4) 3)
   (print (string-tree-count tree))
   (do-string-tree (string value tree) (print (list string value)))
   (print (car (string-tree-remove tree "as" nil)))
   (do-string-tree (string value tree) (print (list string value)))
   tree))

#+test
(let ((tree (make-string-tree)))
  (string-tree-put tree "aasdf" 2 nil)
  (multiple-value-bind (value value-p match-length)
      (string-tree-get tree "aasdf" 0)
    (print (list :value value :value-p value-p :match-length match-length))))


:eof
