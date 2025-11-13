<p align="center"><b>МОНУ НТУУ КПІ ім. Ігоря Сікорського ФПМ СПіСКС</b></p>
<p align="center">
<b>Звіт з лабораторної роботи 5</b><br/>
"Робота з базою даних"<br/>
дисципліни "Вступ до функціонального програмування"
</p>
<p align="right"><b>Студент</b>: Булавчук Данило, КВ-23</p>
<p align="right"><b>Рік</b>: 2025</p>

## Загальне завдання
Реалізувати утиліти для роботи з базою даних, заданою у вигляді CSV файлів. Програма повинна включати:
1.  Визначення утиліт для створення/роботи із записами.
2.  Утиліту для зчитування таблиць з файлів та парсингу значень.
3.  Функцію `select`, що повертає замикання для фільтрації записів.
4.  Утиліту для запису списку записів у файл.
5.  Функції для конвертації записів у інший тип (згідно з варіантом).
6.  Функцію для "красивого" виводу записів.

## Варіант 3
* **База даних:** "Виробництво дронів" (Таблиці: "Виробники дронів", "Дрони")
* **Тип записів:** **Асоціативний список (alist)**
* **Завдання на конвертацію:** Асоціативні списки у геш-таблиці.

---
## Лабораторна робота 5, Варіант 3 (Асоціативний список)

## Лістинг реалізації завдання
* **Допоміжні функції та визначення схем**
```lisp
(defun split-string (string separator)
  "Проста реалізація розділення рядка за символом-роздільником."
  (loop :for start = 0 :then (1+ end)
        :for end = (position separator string :start start)
        :collect (subseq string start end)
        :while end))

(defun safe-parse-integer (str)
  "Безпечне парсення числа, повертає NIL у разі помилки."
  (ignore-errors (parse-integer str)))

(defun clean-value (str)
  "Видаляє зайві пробіли та символи повернення каретки."
  (string-trim '(#\Space #\Newline #\Return) str))

(defparameter *db-schemas*
  (list
   (cons :manufacturers
         (list (list :id #'safe-parse-integer)
               (list :name #'clean-value)
               (list :country #'clean-value)))
   (cons :drones
         (list (list :id #'safe-parse-integer)
               (list :manufacturer-id #'safe-parse-integer)
               (list :model #'clean-value)
               (list :max-range-km #'safe-parse-integer)))))

(defun get-schema (schema-key)
  (cdr (assoc schema-key *db-schemas*)))

```
## Завдання 2: Читання та парсинг CSV
```lisp

(defun parse-csv-line (line schema)
  "Перетворює рядок CSV на асоціативний список (alist) згідно зі схемою."
  (let ((values (split-string line #\,)))
    (loop :for (key parser) :in schema
          :for value :in values
          :collect (cons key (funcall parser (clean-value value))))))

(defun read-csv-file (file-path schema-key)
  "Зчитує CSV-файл і повертає список alist-записів."
  (let ((schema (get-schema schema-key)))
    (with-open-file (stream file-path :direction :input)
      (read-line stream nil nil)
      (loop :for line = (read-line stream nil nil)
            :while line
            :collect (parse-csv-line line schema)))))

```
## Завдання 3: Функція SELECT
```lisp

(defun record-matches-p (record kwargs)
  "Допоміжна функція: перевіряє, чи відповідає запис (alist) фільтрам (plist)."
  (loop :for (key value) :on kwargs :by #'cddr
        :always (equal (cdr (assoc key record)) value)))

(defun select (file-path schema-key)
  "Повертає замикання (лямбда-функцію) для вибірки та фільтрації записів."
  (lambda (&rest kwargs)
    (let ((all-records (read-csv-file file-path schema-key)))
      (if (null kwargs)
          all-records 
          (loop :for record :in all-records
                :when (record-matches-p record kwargs)
                :collect record)))))

```
## Завдання 6: гарний друк
```lisp

(defun pretty-print-record (record)
  "Виводить alist-запис у читабельному вигляді."
  (format t "---~%")
  (loop :for (key . value) :in record
        :do (format t "~16A: ~A~%" key value))
  (format t "---~%"))

(defun pretty-print-records (records)
  (mapc #'pretty-print-record records))

```
## Завдання 5: Конвертація
```lisp

(defun alist-to-hash-table (record)
  "Конвертує один alist-запис у геш-таблицю."
  (let ((ht (make-hash-table)))
    (loop :for (key . value) :in record
          :do (setf (gethash key ht) value))
    ht))
```
## Завдання 4: Запис у CSV
```lisp
(defun format-alist-as-csv (record schema)
  "Перетворює alist-запис у рядок CSV згідно зі схемою (для збереження порядку)."
  (format nil "~{~A~^,~}"
          (loop :for (key) :in schema
                :collect (cdr (assoc key record)))))

(defun write-csv-file (file-path schema-key records)
  "Записує список alist-записів у файл (перезаписуючи його)."
  (let ((schema (get-schema schema-key)))
    (with-open-file (stream file-path :direction :output :if-exists :supersede)
      (format stream "~{~A~^,~}~%" (mapcar #'car schema))
      (loop :for record :in records
            :do (format stream "~A~%" (format-alist-as-csv record schema)))))
  (format t "Файл '~A' успішно збережено.~%" file-path))
```
## Тестові набори та утиліти
1. Вміст файлу `manufacturers.csv`
```lisp
id,name,country
1,AeroVironment,USA
2,DJI,China
3,Ukrspecsystems,Ukraine
4,Parrot SA,France
```
2. Вміст файлу `drones.csv`
```lisp
id,manufacturer_id,model,max_range_km
101,1,RQ-11 Raven,10
102,2,Mavic 3,30
103,3,PD-2,200
104,2,Mini 3 Pro,12
105,3,SHARK,80
```
3. Вміст файлу `usa_manufacturers.csv`
```lisp
ID,NAME,COUNTRY
1,AeroVironment,USA
```
## Код запуску тестів
```lisp
(defun run-all-tests ()
  (format t "--- ТЕСТ 1: Читання та вибірка (select) ---~%")
  (let ((get-manufacturers (select "manufacturers.csv" :manufacturers)))
    (format t "Всі виробники:~%")
    (pretty-print-records (funcall get-manufacturers))

    (format t "~%Виробник з України (фільтр :country \"Ukraine\"):~%")
    (pretty-print-records (funcall get-manufacturers :country "Ukraine"))

    (format t "~%Виробник з ID=2 (фільтр :id 2):~%")
    (pretty-print-records (funcall get-manufacturers :id 2)))

  (format t "~%--- ТЕСТ 2: Вибірка дронів (фільтр :manufacturer_id 3) ---~%")
  (let ((get-drones (select "drones.csv" :drones)))
    (pretty-print-records (funcall get-drones :manufacturer-id 3)))
  
  (format t "~%--- ТЕСТ 3: Конвертація (alist -> hash-table) ---~%")
  (let* ((record-alist (car (funcall (select "manufacturers.csv" :manufacturers) :id 1)))
         (record-ht (alist-to-hash-table record-alist)))
    (format t "Оригінал (alist):~%")
    (pretty-print-record record-alist)
    (format t "Конвертований (hash-table):~%")
    (print record-ht))
    
  (format t "~%--- ТЕСТ 4: Запис у CSV ---~%")
  (let* ((get-manufacturers (select "manufacturers.csv" :manufacturers))
         (usa-records (funcall get-manufacturers :country "USA")))
    (write-csv-file "usa_manufacturers.csv" :manufacturers usa-records)
    (format t "Вміст файлу 'usa_manufacturers.csv':~%")
    (pretty-print-records (funcall (select "usa_manufacturers.csv" :manufacturers)))))
```
## Тестування
Результат виконання (load "lab5.lisp")
```lisp
--- ТЕСТ 1: Читання та вибірка (select) ---
Всі виробники:
---
ID: 1
NAME: AeroVironment
COUNTRY: USA
---
---
ID: 2
NAME: DJI
COUNTRY: China
---
---
ID: 3
NAME: Ukrspecsystems
COUNTRY: Ukraine
---
---
ID: 4
NAME: Parrot SA
COUNTRY: France
---

Виробник з України (фільтр :country "Ukraine"):
---
ID: 3
NAME: Ukrspecsystems
COUNTRY: Ukraine
---

Виробник з ID=2 (фільтр :id 2):
---
ID: 2
NAME: DJI
COUNTRY: China
---

--- ТЕСТ 2: Вибірка дронів (фільтр :manufacturer_id 3) ---
---
ID: 103
MANUFACTURER-ID: 3
MODEL: PD-2
MAX-RANGE-KM: 200
---
---
ID: 105
MANUFACTURER-ID: 3
MODEL: SHARK
MAX-RANGE-KM: 80
---

--- ТЕСТ 3: Конвертація (alist -> hash-table) ---
Оригінал (alist):
---
ID: 1
NAME: AeroVironment
COUNTRY: USA
---
Конвертований (hash-table):

#<HASH-TABLE :TEST EQL :COUNT 3 {11011916C3}>
--- ТЕСТ 4: Запис у CSV ---
Файл 'usa_manufacturers.csv' успішно збережено.
Вміст файлу 'usa_manufacturers.csv':
---
ID: 1
NAME: AeroVironment
COUNTRY: USA
---
T
```