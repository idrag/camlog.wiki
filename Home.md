





# Introduction


This package provides functions for date arithmetics in the Gregorian
calendar : 



*  Converting a date to an integer indicating the difference from a
fixed reference date (see `year-zero`) to the given date
specified with year, month, and day.

*  Computing a new date from a given date by adding or subtracting
certain number of days.

*  Computing the difference in days between two dates.



The implementation is inspired by the date arithmetic example from
Chapter 4 of Paul Graham's _ANSI Common Lisp_ (Prentice Hall, 1996),
but with several improvements in terms of efficiency. Most notably,
converting a date to an integer is done in fixed time, and the same
(nearly) holds for the conversion of an integer to date.



## Limitations 


The current limitation of the implementation is that it applies the
Gregorian calendar linearly for dates prior to 15 October 1582, the
first day of the Gregorian calendar.  A correct implementation would:



*  Recognize that days 5-14 in October 1582 do not exist in the
Gregorian Calendar, because October 4 was followed by October 15 to
compensate for the accumulated drift of the Julian calendar.

*  Apply Julian calendar for all dates between January 1 45 BC and
October 4, 1582.

*  Optionally apply the pre-Julian Roman calendar (with normal and
intercalary years) for dates before 1 January 45 BC, to coincide (more
or less) with the official Roman state calendar.  However, since there
was no strict automatism for adding intercalary years in the period
before Julius Ceasar's calendar reform (this was done by the
pontifices, with frequent omissions), the utility of this is highly
questionable, having in mind the added complexity.




## Note on Negative Years


Years can be represented by negative integers, but these need to be
interpreted carefully.  For instance, integer -5 does not represent
year 5 BC (or BCE), but in fact year 6 BC (or BCE).

The reason for this is in the fact that there was no year zero:
immediately after the 31 December of year 1 BC (or BCE), there came 1
January 1 AD (or CE). Therefore, any year _n_ where _n_<1 in fact
represents year _-n+1_ BC (or BCE).


# Basic Setting


The 

```lisp
(defconstant number-of-months 12
  "The number of months in a year.")

(defconstant month-short-names
  '(jan feb mar apr may jun jul aug sep oct nov dec)
  "Short (three-letter) English month names.")

(defconstant month-long-names
  '(january february march april may june
    july august september october december)
  "Long English month names.")

```


```lisp

(defun month-number (month)
  "Returns the nymber 1..12 of the given month."
  (typecase month
    (symbol (let ((pos (or (position month month-short-names)
                           (position month month-long-names))))
              (unless (null pos) (1+ pos))))
    (integer (and (> month 0)
                  (<= month number-of-months)
                  number))))

```

<<<bar>>>

```lisp

(defun leap-year-p (year)
  (and (zerop (mod year 4))
       (or (zerop (mod year 400))
           (not (zerop (mod year 100))))))

(defconstant month-start-non-leap-year
  (apply #'vector
         (cons 0
               (reverse (maplist #'(lambda (lst) (apply #'+ lst))
                        (reverse (mapcar #'month-days-non-leap-year
                                         month-short-names))))))
  "A vector, where value for index i (0..number-of-months) gives the
   number of days from the start of a non-leap year to the first day
   of month i+1.")

(defun year-days (year)
  "Returns the number of days in the given year."
  (+ (svref month-start-non-leap-year number-of-months)
     (if (leap-year-p year) 1 0)))

(defconstant year-days-non-leap
  (svref month-start-non-leap-year number-of-months)
  "Number of days in a non-leap year.")

(defconstant year-zero 2000
  "An arbitrarily chosen zero year for the calculation of date values.")

(defun count-multiples (a b k)
  "Computes the number of multiples of k occuring in the range
   of natural integers >=a and <b."
  (let ((qa (ceiling a k))
        (qb (ceiling b k)))
    (max 0 (- qb qa))))

(defun count-leap-years-between (start end)
  "Computes the number of leap years between year `start` and
   year `end` (not including `end`)."
  (- (count-multiples start end 4)
```
Subtract any year divisble by 100 but not divisble by 400

```lisp
     (- (count-multiples start end 100)
        (count-multiples start end 400))))

(defun year->ndays (year)
  "Returns the number of days between the first day of year-zero and
   the first day of the given year."
  (flet ((compute-days (start until)
```
Multiply the number of intervening years with the
non-leap year duration in days (365). Add a day for each
leap year.

```lisp
           (+ (* (- until start) (svref month-start-non-leap-year number-of-months))
              (count-leap-years-between start until))))
    (cond
      ((> year year-zero) (compute-days year-zero year))
      ((< year year-zero) (- (compute-days year year-zero)))
      (t 0))))

(defun month->ndays (year month)
  "Returns the number of days between the first day of the given year and
   the first day of the given month in that year."
  (let ((ix (- (month-number month) 1))
    (+ (svref month-start-non-leap-year ix)
       (if (and (>= ix 2) (leap-year-p year)) 1 0)))))

(defun month-days (year month)
  (let ((month-num (month-number month)))
    (+ (month-days-non-leap-year month-num)
       (if (and (= month-num 2) (leap-year-p year)) 1 0))))
                                    
(defun date->ndays (year month day)
  "Returns the number of days between the first day of year-zero and
   the given date."
  (+ (year->ndays year)
     (month->ndays year month)
     (- day 1)))

```


Now we come to the reverse problem: given the number of days since
year-zero, compute the year, day and month, taking into account the
leap years.

```lisp

(defun ndays->date (ndays)
  (let ((year-guess (+ year-zero (floor ndays
                                 (+ year-days-non-leap (if (plusp ndays) 1 0)))))) 
    (do ((year year-guess (1+ year))
         (year-days (year-days year-guess) (year-days (1+ year)))
         (diff (- ndays (date->numdays year-guess 1 1)) (- diff year-days)))
        ((< diff year-days)
         (do ((month 2 (1+ month))
              (offset (month->ndays year 2)
                      (if (< month number-of-months)
                          (month->ndays year (1+ month))
                          (1+ year-days-non-leap)))
              (prev-offset 0 offset))
             ((< diff offset)
              (values year (- month 1) (1+ (- diff prev-offset)))))))))

      

(defun test-correct-year (year)
  (do ((month 1 (1+ month)))
      ((> month number-of-months) 'done)
    (let ((days-in-month (month-days year month)))
      (do ((day 1 (1+ day)))
          ((>= day days-in-month))
        (let ((ndays (date->ndays year month day)))
          (multiple-value-bind (rev-year rev-month rev-day) (ndays->date ndays)
            (unless (and (eql year rev-year)
                         (eql month rev-month)
                         (eql day rev-day))
              (error (format nil "Mismatch: ~a-~a-~a -> ~@d -> ~a-~a-~a"
                             year month day ndays rev-year rev-month rev-day)))))))))

(defun test-correct-century (century)
  (do ((year (1+ (* 100 (- century 1))) (1+ year))
       (count 1 (1+ count)))
      ((> count 100) 'done)
    (test-correct-year year)))

(defun test-correct-millenium (millenium)
  (do ((century (1+ (* 10 (- millenium 1))) (1+ century))
       (count 1 (1+ count)))
      ((> count 10) 'done)
    (test-correct-century century)))
       

(defun test-correct-ndays-range (ndays-start &optional (ndays-length (1+ year-days-non-leap)))
  (do ((nd ndays-start (1+ nd))
       (count 1 (1+ count)))
      ((> count ndays-length) 'done)
    (multiple-value-bind (year month day) (ndays->date nd)
      (let ((rev-nd (date->ndays year month day)))
        (unless (eql nd rev-nd)
          (error (format nil "Mismatch: ~@d -> ~a-~a-~a -> ~@d"
                         nd year month day rev-nd)))))))

(defun date- (year1 month1 day1 year2 month2 day2)
  "Computes the difference in days between year2-month2-day2 (the start date)
   and year1-month1-day1 (the end date)."
  (- (date->ndays year1 month1 day1) (date->ndays year2 month2 day2)))

(defun date+ (year month day ndays)
  "Computes date that comes ndays after year-month-day."
  (ndays->date (+ (date->ndays year month day) ndays)))

```

And here is the extract: 


```lisp
(defun month-p (lit)
  "Checks if the given literal is a valid month."
  (typecase lit
    (symbol (or (member lit month-short-names)
                (member lit month-long-names)))
    (integer (and (> lit 0)
                  (<= lit number-of-months)))))
```


And the chunk:


```lisp
<<bar>>=
|#
(defun month-days-non-leap-year (month)
  (case month
    ((jan mar may jul aug oct dec
          january march july august october december
          1 3 5 7 8 10 12)
     31)
    ((feb february 2)
     28)
    ((apr jun sep nov
          april june september november
          4 6 9 11)
     30)))
#|

```
