#lang racket
;; Taller 2 – Programación Declarativa
;; Soluciones en Racket

;; ----------------------------------------------------
;; Ejercicio 1 – Contar elementos positivos en una lista
(define (contar-positivos lst)
  (length (filter positive? lst)))

;; ----------------------------------------------------
;; Ejercicio 2 – Generar lista de cuadrados pares
(define (cuadrados-pares lst)
  (map (λ (x) (* x x)) (filter even? lst)))

;; ----------------------------------------------------
;; Ejercicio 3 – Calcular el factorial de un número
(define (factorial n)
  (cond [(zero? n) 1]
        [(and (integer? n) (>= n 0)) (* n (factorial (sub1 n)))]
        [else (error 'factorial "n debe ser un entero >= 0")]))
        
;; ----------------------------------------------------
;; Ejercicio 4 – Elevar cada número al cubo
(define (elevar-al-cubo lst)
  (map (λ (x) (expt x 3)) lst))

;; ----------------------------------------------------
;; Ejercicio 5 – Sumar todos los elementos impares
(define (sumar-impares lst)
  (foldl + 0 (filter odd? lst)))

;; ----------------------------------------------------
;; Ejercicio 6 – Determinar si una lista contiene números negativos
(define (contiene-negativos? lst)
  (ormap negative? lst))

;; ----------------------------------------------------
;; Ejercicio 7 – Calcular la suma acumulada de una lista
(define (suma-acumulada lst)
  (reverse
    (cdr
    (foldl (λ (x acc)
              (define suma (+ (car acc) x))      
              (cons suma (cons suma (cdr acc))))
            (cons 0 '())
            lst))))

;; ----------------------------------------------------
;; Ejercicio 8 – Concatenar cadenas de texto en una lista
(define (concatenar-cadenas lst)
  (foldl string-append "" lst))

;; ----------------------------------------------------
;; Ejercicio 9 – Generar lista con el doble de los números > 5
(define (doble-mayores-a-5 lst)
  (map (λ (x) (* 2 x))
        (filter (λ (x) (> x 5)) lst)))

;; ----------------------------------------------------
;; Ejercicio 10 – Invertir el orden de una lista
(define (invertir lst)
  (foldl (λ (x acc) (cons x acc)) '() lst))

;; ----------------------------------------------------
;; Ejercicio 11 – Función que recibe una función como parámetro
(define (aplicar-a-lista f lst)
  (map f lst))
(define (cuadrado x) (* x x))

;; ----------------------------------------------------
;; Ejercicio 12 – Reto integrador: promedio de los números > 5
(define (promedio-mayores-a-5 lst)
  (define mayores (filter (λ (x) (> x 5)) lst))
  (define suma (foldl + 0 mayores))
  (define n (foldl + 0 (map (λ (_x) 1) mayores)))
  (if (= n 0)
      0.0
      (exact->inexact (/ suma n))))


(module+ main
  (displayln (contar-positivos '(3 -2 7 0 -5 9)))        ; 3
  (displayln (cuadrados-pares '(1 2 3 4 5 6 7 8)))       ; (4 16 36 64)
  (displayln (factorial 5))                               ; 120
  (displayln (elevar-al-cubo '(2 3 4)))                   ; (8 27 64)
  (displayln (sumar-impares '(1 2 3 4 5 6 7)))            ; 16
  (displayln (contiene-negativos? '(5 9 -3 2)))           ; #t
  (displayln (suma-acumulada '(1 2 3 4)))                 ; (1 3 6 10)
  (displayln (concatenar-cadenas '("Hola" " " "Mundo")))  ; "Hola Mundo"
  (displayln (doble-mayores-a-5 '(3 6 8 2 10)))           ; (12 16 20)
  (displayln (invertir '(1 2 3 4)))                       ; (4 3 2 1)
  (displayln (aplicar-a-lista cuadrado '(1 2 3 4)))       ; (1 4 9 16)
  (displayln (promedio-mayores-a-5 '(3 8 10 4 9 2 7))))   ; 8.5
