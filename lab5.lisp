(defstruct manufacturer
  name
  country
  year)

(defstruct drone
  model
  manufacturer
  speed)

(defun read-table (pathspec)
  (let ((path (probe-file pathspec)))
    (if path
        (with-open-file (stream path :direction :input)
          (loop for line = (read-line stream nil)
                while line
                collect (string-trim '(#\return) line))) 
        (error "No file: ~A" pathspec))))

(defun read-records (pathspec constructor)
  (let ((lines (cdr (read-table pathspec))))
    (format t "Lines read: ~A~%" lines)
    (loop for line in lines
          for parts = (split-csv-line line)
          collect (apply constructor parts))))

(defun split-csv-line (line &optional (delimiter #\;))
  (let ((start 0)
        (parts '()))
    (loop for i from 0 to (1- (length line))
          for char = (aref line i)
          do (if (char= char delimiter)
                 (progn
                   (push (subseq line start i) parts)
                   (setf start (1+ i)))))
    (push (subseq line start) parts)
    (nreverse parts)))

(defun read-manufacturers (pathspec)
  (read-records pathspec
                (lambda (name country year)
                  (make-manufacturer :name name
                                     :country country
                                     :year (parse-integer year)))))

(defun read-drones (pathspec)
  (read-records pathspec
                (lambda (model manufacturer speed)
                  (make-drone :model model
                              :manufacturer manufacturer
                              :speed (parse-integer speed)))))


(defun print-table (filtered-records type)
  (if (eq type 'manufacturer)
      (progn
        (format t "~%~A~%" (format nil "~{~15A~^ | ~}" '("Manufacturer" "Country" "Year")))
        (format t "~A~%" (format nil "~{~15A~^---~}" '("----------------" "----------------" "----------------")))
        (dolist (record filtered-records)
          (format t "~15A | ~15A | ~15A~%"
                  (manufacturer-name record)
                  (manufacturer-country record)
                  (manufacturer-year record))))
      (progn
        (format t "~%~A~%" (format nil "~{~15A~^ | ~}" '("Drone Model" "Manufacturer" "Speed")))
        (format t "~A~%" (format nil "~{~15A~^---~}" '("----------------" "----------------" "----------------")))
        (dolist (record filtered-records)
          (format t "~15A | ~15A | ~15A~%"
                  (drone-model record)
                  (drone-manufacturer record)
                  (drone-speed record)))))
  (format t "~%"))

(defun select (pathspec &optional (type 'manufacturer))
  (lambda (&rest filters)
    (let ((records (if (eq type 'manufacturer)
                       (read-manufacturers pathspec)
                       (read-drones pathspec))))
      (let ((filtered-records
              (remove-if-not
               (lambda (record)
                 (loop for (key value) on filters by #'cddr
                       always (equal (slot-value record
                                                 (intern (symbol-name key) "COMMON-LISP-USER"))
                                     (if (eq key :year) (parse-integer value) value))))
               records)))

        (print-table filtered-records type)
        (let ((output-path (format nil "filtered_~A.csv"
                                   (if (eq type 'manufacturer) "manufacturers" "drones"))))
          (write-table filtered-records output-path type))))))

(defun write-table (records pathspec &optional (type 'manufacturer))
  (with-open-file (stream pathspec :direction :output :if-exists :supersede)
    (format t "Writing to file: ~A~%" pathspec)
    (write-headers stream type)
    (dolist (record records)
      (cond ((eq type 'manufacturer)
             (format stream "~A;~A;~A~%" 
                     (manufacturer-name record)
                     (manufacturer-country record)
                     (manufacturer-year record)))
            ((eq type 'drone)
             (format stream "~A;~A;~A~%" 
                     (drone-model record)
                     (drone-manufacturer record)
                     (drone-speed record)))))))

(defun write-headers (stream type)
  (cond ((eq type 'manufacturer)
         (format stream "Name;Country;Year~%"))
        ((eq type 'drone)
         (format stream "Model;Manufacturer;Speed~%"))))

(defun struct-to-hashtable (record)
  (let ((table (make-hash-table :test 'equal)))
    (dolist (slot (list-all-slots record))
      (setf (gethash slot table) (slot-value record slot)))
    table))

(defun list-all-slots (record)
  (let ((type (type-of record)))
    (mapcar #'car (struct-slots type))))

(defun struct-slots (type)
  (case type
    (manufacturer '((name . manufacturer-name)
                    (country . manufacturer-country)
                    (year . manufacturer-year)))
    (drone '((model . drone-model)
             (manufacturer . drone-manufacturer)
             (speed . drone-speed)))
    (otherwise (error "Unknown struct type: ~A" type))))

(defun convert-to-hashtable (records)
  (mapcar #'struct-to-hashtable records))

(defparameter *data-directory* "c:/Users/ovade/Desktop/Study/portacle/projects/")

(defun test-read-table ()
  (let ((path (merge-pathnames "manufacturers.csv" *data-directory*)))
    (format t "===== Running test for read-table =====~%")
    (let ((lines (read-table path)))
      (assert (not (null lines)) nil "Failed to read table")
      (format t "Lines read:~%")
      (dolist (line lines)
        (format t "~A~%" line))
      (format t "===== End of read-table test =====~%")
      (format t "~%"))))

(defun test-read-manufacturers ()
  (let ((path (merge-pathnames "manufacturers.csv" *data-directory*)))
    (format t "===== Running test for read-manufacturers =====~%")
    (let ((manufacturers (read-manufacturers path)))
      (assert (every #'(lambda (m) (and (manufacturer-name m)
                                        (manufacturer-country m)
                                        (manufacturer-year m))) manufacturers)
              nil "Invalid manufacturer record")
      (format t "Manufacturers read:~%")
      (dolist (m manufacturers)
        (format t "~A~%" m))
      (format t "===== End of read-manufacturers test =====~%")
      (format t "~%"))))

(defun test-write-manufacturers ()
  (let ((path (merge-pathnames "filtered_manufacturers.csv" *data-directory*)))
    (format t "===== Running test for write-table with manufacturers =====~%")
    (let ((manufacturers (read-manufacturers (merge-pathnames "manufacturers.csv" *data-directory*))))
      (write-table manufacturers path 'manufacturer)
      (let ((file-contents (with-open-file (stream path)
                             (loop for line = (read-line stream nil)
                                   while line
                                   collect line))))
        (format t "Lines read from the file:~%")
        (dolist (line file-contents)
          (format t "~A~%" line))
        (assert file-contents nil "Write test failed")
        (format t "Test passed: File contains data~%")))
    (format t "===== End of write-manufacturers test =====~%")
    (format t "~%")))

(defun test-write-drones ()
  (let ((path (merge-pathnames "filtered_drones.csv" *data-directory*)))
    (format t "===== Running test for write-table with drones =====~%")
    (let ((drones (read-drones (merge-pathnames "drones.csv" *data-directory*))))
      (write-table drones path 'drone)
      (let ((file-contents (with-open-file (stream path)
                             (loop for line = (read-line stream nil)
                                   while line
                                   collect line))))
        (format t "Lines read from the file:~%")
        (dolist (line file-contents)
          (format t "~A~%" line))
        (assert file-contents nil "Write test failed")
        (format t "Test passed: File contains data~%")))
    (format t "===== End of write-drones test =====~%")
    (format t "~%")))

(defun test-select-manufacturers ()
  (let ((path (merge-pathnames "manufacturers.csv" *data-directory*)))
    (format t "===== Running test for select with manufacturers =====~%")
    (let ((filtered (funcall (select path 'manufacturer) :country "USA")))
      (assert (every #'(lambda (m) (equal (manufacturer-country m) "USA")) filtered)
              nil "Filtering by country failed")
      (format t "Test passed: Filtered manufacturers~%")
      (format t "===== End of select-manufacturers test =====~%")
      (format t "~%"))))

(defun test-select-drones ()
  (let ((path (merge-pathnames "drones.csv" *data-directory*)))
    (format t "===== Running test for select with drones =====~%")
    (let ((filtered (funcall (select path 'drone) :speed 100)))
      (assert (every #'(lambda (d) (= (drone-speed d) 100)) filtered)
              nil "Filtering by speed failed")
      (format t "Test passed: Filtered drones~%")
      (format t "===== End of select-drones test =====~%")
      (format t "~%"))))

(defun test-convert-to-hashtable ()
  (let ((path (merge-pathnames "manufacturers.csv" *data-directory*)))
    (format t "===== Running test for convert-to-hashtable =====~%")
    (let ((manufacturers (read-manufacturers path)))
      (let ((hashtables (convert-to-hashtable manufacturers)))
        (assert (every #'hash-table-p hashtables) nil "Conversion failed")
        (format t "Test passed: Conversion to hashtable successful~%")
        (format t "===== End of convert-to-hashtable test =====~%")
        (format t "~%")))))

  (defun run-all-tests ()
    (format t "===== Running all tests... =====~%")
    (test-read-table)
    (test-read-manufacturers)
    (test-write-manufacturers)
    (test-write-drones)
    (test-select-manufacturers)
    (test-select-drones)
    (test-convert-to-hashtable)
    (format t "===== All tests completed. =====~%"))
