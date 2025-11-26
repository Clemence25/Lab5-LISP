<p align="center"><b>МОНУ НТУУ КПІ ім. Ігоря Сікорського ФПМ СПіСКС</b></p>
<p align="center">
<b>Звіт до лабораторної роботи 5</b><br/>
"Робота з базою даних"<br/>
дисципліни "Вступ до функціонального програмування"
</p>

<p align="right"> 
<b>Студент</b>: 
 Оваденко Владислава КВ-21</p>

<p align="right"><b>Рік</b>: 2025</p>

## Загальне завдання
В роботі необхідно реалізувати утиліти для роботи з базою даних, заданою за варіантом
(п. 5.1.1). База даних складається з кількох таблиць. Таблиці представлені у вигляді CSV
файлів. При зчитуванні записів з таблиць, кожен запис має бути представлений певним
типом в залежності від варіанту: структурою, асоціативним списком або геш-таблицею.
1. Визначити структури та/або утиліти для створення записів з таблиць (в залежності
від типу записів, заданого варіантом).
2. Розробити утиліту(-и) для зчитування таблиць з файлів. Значення колонок мають
бути розібрані відповідно до типу даних у них. Наприклад, рядок — це просто
рядок; числові колонки необхідно розібрати як цілі числа або числа з рухомою
крапкою.
3. Розробити функцію select , яка отримує на вхід шлях до файлу з таблицею, а
також якийсь об'єкт, який дасть змогу зчитати записи конкретного типу або
структури. Це може бути ключ, список з якоюсь допоміжною інформацією, функція і
т. і. За потреби параметрів може бути кілька. select повертає лямбда-вираз,
який, в разі виклику, виконує "вибірку" записів з таблиці, шлях до якої було
передано у select . При цьому лямбда-вираз в якості ключових параметрів може
отримати на вхід значення полів записів таблиці, для того щоб обмежити вибірку
лише заданими значеннями (виконати фільтрування). Вибірка повертається у
вигляді списку записів.
4. Написати утиліту(-и) для запису вибірки (списку записів) у файл.
5. Написати функції для конвертування записів у інший тип (в залежності від
варіанту):
-структури у геш-таблиці
-геш-таблиці у асоціативні списки
-асоціативні списки у геш-таблиці
6. Написати функцію(-ї) для "красивого" виводу записів таблиці (pretty-print).

## Варіант 1
База даних: Виробництво дронів. Тип записів: Структура.

## Лістинг реалізації завдання
```lisp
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
```
## Тестові набори та утиліти
```lisp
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
```
##Тестування
```lisp
CL-USER> (run-all-tests)
===== Running all tests... =====
===== Running test for read-table =====
Lines read:
Name;Country;Year
Manufacturer1;China;2000
Manufacturer2;France;2005
Manufacturer3;USA;2010
===== End of read-table test =====

===== Running test for read-manufacturers =====
Lines read: (Manufacturer1;China;2000 Manufacturer2;France;2005
             Manufacturer3;USA;2010)
Manufacturers read:
#S(MANUFACTURER :NAME Manufacturer1 :COUNTRY China :YEAR 2000)
#S(MANUFACTURER :NAME Manufacturer2 :COUNTRY France :YEAR 2005)
#S(MANUFACTURER :NAME Manufacturer3 :COUNTRY USA :YEAR 2010)
===== End of read-manufacturers test =====

===== Running test for write-table with manufacturers =====
Lines read: (Manufacturer1;China;2000 Manufacturer2;France;2005
             Manufacturer3;USA;2010)
Writing to file: c:/Users/ovade/Desktop/Study/portacle/projects/filtered_manufacturers.csv
Lines read from the file:
Name;Country;Year
Manufacturer1;China;2000
Manufacturer2;France;2005
Manufacturer3;USA;2010
Test passed: File contains data
===== End of write-manufacturers test =====

===== Running test for write-table with drones =====
Lines read: (DroneA;Manufacturer1;100 DroneB;Manufacturer2;150
             DroneC;Manufacturer3;120)
Writing to file: c:/Users/ovade/Desktop/Study/portacle/projects/filtered_drones.csv
Lines read from the file:
Model;Manufacturer;Speed
DroneA;Manufacturer1;100
DroneB;Manufacturer2;150
DroneC;Manufacturer3;120
Test passed: File contains data
===== End of write-drones test =====

===== Running test for select with manufacturers =====
Lines read: (Manufacturer1;China;2000 Manufacturer2;France;2005
             Manufacturer3;USA;2010)

Manufacturer    | Country         | Year           
------------------------------------------------------
Manufacturer3   | USA             | 2010           

Writing to file: filtered_manufacturers.csv
Test passed: Filtered manufacturers
===== End of select-manufacturers test =====

===== Running test for select with drones =====
Lines read: (DroneA;Manufacturer1;100 DroneB;Manufacturer2;150
             DroneC;Manufacturer3;120)

Drone Model     | Manufacturer    | Speed          
------------------------------------------------------
DroneA          | Manufacturer1   | 100            

Writing to file: filtered_drones.csv
Test passed: Filtered drones
===== End of select-drones test =====

===== Running test for convert-to-hashtable =====
Lines read: (Manufacturer1;China;2000 Manufacturer2;France;2005
             Manufacturer3;USA;2010)
Test passed: Conversion to hashtable successful
===== End of convert-to-hashtable test =====

===== All tests completed. =====
NIL
CL-USER> 
```
```lisp

```