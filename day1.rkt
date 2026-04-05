#lang racket

;; {X: 0, Y: 0}
;; NORTH -> take Y + N
;; EAST -> take X + N
;; SOUTH -> take Y - N
;; WEST -> take X - N

(define (parse instruction)
  (let ([instruction (string-trim instruction)])
    (cons (if (char=? (string-ref instruction 0) #\L) -1 1)
          (string->number (substring instruction 1)))))
(parse "L3")

(define (simulate position turn_steps)
  (match-let ([(cons (cons x y) direction) position]
              [(cons turn steps) turn_steps])
    (let* ([direction (modulo (+ direction turn) 4)]
           [signed_steps (* (if (> direction 1) -1 1) steps)])
      (cons (if (odd? direction) (cons (+ x signed_steps) y)
                (cons x (+ y signed_steps))) direction))))
(simulate  (cons '(0 . 0) 0) '(-1 . 3))

(define (execute position instructions)
  (match instructions [`() position]
         [(cons f r) (execute (simulate position (parse f)) r)]))
(execute (cons '(0 . 0) 0) (list "L3" "L3" "L3" "R3"))

(define (shortest_route fpath)
  (match-let* ([input (string-split (file->string fpath) ",")]
               [(cons (cons x y) _) (execute (cons '(0 . 0) 0)  input)])
    (abs (+ x y))))
(shortest_route "day1.input")
