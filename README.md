<p align="center"><b>МОНУ НТУУ КПІ ім. Ігоря Сікорського ФПМ СПіСКС</b></p>
<p align="center">
<b>Звіт з лабораторної роботи 5</b><br/>
"Робота з базою даних"<br/>
дисципліни "Вступ до функціонального програмування"
</p>
<p align="right"><b>Студент</b>: Лисенко Віталій КВ-22</p>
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
- структури у геш-таблиці
- геш-таблиці у асоціативні списки
- асоціативні списки у геш-таблиці
6. Написати функцію(-ї) для "красивого" виводу записів таблиці (pretty-print).

## Варіант 1
Виробництво дронів. Структура 

## Лістинг реалізації завдання
```lisp
(defstruct manufacturer
  mid         ; Manufacturer ID (Число)
  mname       ; Назва виробника (Текст)
  country)    ; Країна (Текст)

(defstruct drone
  did         ; Drone ID (Число)
  model       ; Назва моделі (Текст)
  mid-fk      ; Foreign Key Manufacturer ID (Число)
  max-speed)  ; Максимальна швидкість (Число)

;; Рекурсивне розбиття рядка на список частин за роздільником
(defun str-split-recur (target &optional (separator #\,))
  (let ((pos (position separator target)))
    (if pos
        (cons (subseq target 0 pos) (str-split-recur (subseq target (1+ pos)) separator))
        (list target))))

;; Очищує рядок від пробілів та керуючих символів
(defun clean-text (s)
  (string-trim '(#\Space #\Tab #\Newline #\Return) s))

;; Спробує розпарсити ціле число, інакше поверне чистий рядок
(defun parse-value (s)
  (let ((cleaned (clean-text s)))
    (or (ignore-errors (parse-integer cleaned)) cleaned)))

;; Конвертує список частин рядка в структуру MANUFACTURER
(defun build-manufacturer-rec (parts)
  (make-manufacturer :mid (parse-value (first parts))
                     :mname (clean-text (second parts))
                     :country (clean-text (third parts))))

;; Конвертує список частин рядка в структуру DRONE
(defun build-drone-rec (parts)
  (make-drone :did (parse-value (first parts))
              :model (clean-text (second parts))
              :mid-fk (parse-value (third parts))
              :max-speed (parse-value (fourth parts))))

;; Зчитує файл і застосовує builder-func до кожного рядка
(defun read-db-file (file-path builder-func)
  (let ((data-list nil))
    (with-open-file (stream file-path :direction :input :if-does-not-exist nil)
      (when stream
        (loop for line = (read-line stream nil)
              while line
              do (push (funcall builder-func (str-split-recur line)) data-list))))
    (nreverse data-list)))

;; Універсальний диспетчер для отримання поля структури за ключем
(defun get-struct-field (record key)
  (cond 
    ((typep record 'manufacturer)
     (case key
       (:mid (manufacturer-mid record))
       (:mname (manufacturer-mname record))
       (:country (manufacturer-country record))))
    ((typep record 'drone)
     (case key
       (:did (drone-did record))
       (:model (drone-model record))
       (:mid-fk (drone-mid-fk record))
       (:max-speed (drone-max-speed record))))))

;; Повертає функцію-замикання для фільтрації даних
(defun select-from-db (filepath record-type)
  (let* ((builder (cond ((eq record-type :manufacturer) #'build-manufacturer-rec)
                        ((eq record-type :drone) #'build-drone-rec)
                        (t (error "Unknown record type"))))
         (records (read-db-file filepath builder)))
    
    (lambda (&rest filter-criteria)
      (if (null filter-criteria)
          records
          ;; Використовуємо EVERY для перевірки, чи кожен критерій відповідає запису
          (remove-if-not 
           (lambda (entry)
             (loop for (k v) on filter-criteria by #'cddr
                   always (let ((entry-val (get-struct-field entry k)))
                            (if (stringp v)
                                (string-equal entry-val v)
                                (equal entry-val v)))))
           records)))))

;; Конвертує структуру у геш-таблицю
(defun struct-to-hash-table (s)
  (let ((h (make-hash-table :test #'equal)))
    (cond
      ((typep s 'manufacturer)
       (setf (gethash :mid h) (manufacturer-mid s))
       (setf (gethash :mname h) (manufacturer-mname s))
       (setf (gethash :country h) (manufacturer-country s)))
      ((typep s 'drone)
       (setf (gethash :did h) (drone-did s))
       (setf (gethash :model h) (drone-model s))
       (setf (gethash :mid-fk h) (drone-mid-fk s))
       (setf (gethash :max-speed h) (drone-max-speed s))))
    h))

;; Вивід
(defun display-records (recs)
  (format t "~%--- DB QUERY RESULTS ---~%")
  (dolist (r recs)
    (format t "~A~%" r))
  (format t "--------------------------~%"))
```

### Тестові набори та утиліти
```lisp
;; Тестування
(defun run-lab-demo ()
  (with-open-file (out "manufacturers.csv" :direction :output :if-exists :supersede)
    (write-line "1,SkyCorp,USA" out)
    (write-line "2,AeroFlow,China" out))
  
  (with-open-file (out "drones.csv" :direction :output :if-exists :supersede)
    (write-line "100,Predator-X,1,150" out)
    (write-line "101,Quadcopter-5,2,80" out)
    (write-line "102,HawkEye-Pro,1,120" out))

  (format t "~%Вибірка усіх виробників:~%")
  (let ((select-man (select-from-db "manufacturers.csv" :manufacturer)))
    (display-records (funcall select-man)))
  
  (format t "~%Фільтрування дронів за ідентифікатором виробника (1):~%")
  (let ((select-drone (select-from-db "drones.csv" :drone)))
    (let ((us-drones (funcall select-drone :mid-fk 1)))
      (display-records us-drones)
      
      (format t "~%Конвертування першого знайденого дрону у геш-таблицю:~%")
      (let ((hash-rec (struct-to-hash-table (first us-drones))))
        (maphash #'(lambda (k v) (format t "  ~A: ~A~%" k v)) hash-rec)))))

(run-lab-demo)
```

### Тестування
```lisp
Вибірка усіх виробників:

--- DB QUERY RESULTS ---
#S(MANUFACTURER :MID 1 :MNAME SkyCorp :COUNTRY USA)
#S(MANUFACTURER :MID 2 :MNAME AeroFlow :COUNTRY China)
--------------------------

Фільтрування дронів за ідентифікатором виробника (1):

--- DB QUERY RESULTS ---
#S(DRONE :DID 100 :MODEL Predator-X :MID-FK 1 :MAX-SPEED 150)
#S(DRONE :DID 102 :MODEL HawkEye-Pro :MID-FK 1 :MAX-SPEED 120)
--------------------------

Конвертування першого знайденого дрону у геш-таблицю:
  DID: 100
  MODEL: Predator-X
  MID-FK: 1
  MAX-SPEED: 150
```