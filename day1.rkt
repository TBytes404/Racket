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

(define (simulate direction block turn_steps)
  (match-let ([(cons x y) block]
              [(cons turn steps) turn_steps])
    (let* ([direction (modulo (+ direction turn) 4)]
           [sign (if (> direction 1) -1 1)])
      (cons direction (map (lambda (step)
                   (if (odd? direction) (cons (+ x (* sign step)) y)
                       (cons x (+ y (* sign step))))) (range steps 0 -1))))))
(simulate 0 '(0 . 0) '(-1 . 3))

(define test_input (list "R8" "R4" "R4" "R8"))

(define (final_destination_distance simulation instructions)
  (match-let ([(cons direction (cons block _)) simulation])
    (match instructions ['() (match-let ([(cons x y) block]) (abs (+ x y))) ]
           [(cons f r) (final_destination_distance
                        (simulate direction block (parse f)) r)])))
(final_destination_distance '(0 . ((0 . 0))) test_input)

(define (visited_twice_distance visited simulation instructions)
  (match-let ([(cons direction coords) simulation])
    (match (findf (lambda (block) (member block visited)) coords)
      [(cons x y) (abs (+ x y))]
      [#f (match instructions ['() '()]
                 [(cons f r) (visited_twice_distance (append coords visited)
                   (simulate direction (car coords) (parse f)) r)])])))
(visited_twice_distance '() '(0 . ((0 . 0))) test_input)

(define input (string-split (file->string "day1.input") ","))
(final_destination_distance '(0 . ((0 . 0))) input)
(visited_twice_distance '() '(0 . ((0 . 0))) input)
