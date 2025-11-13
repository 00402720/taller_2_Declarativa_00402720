#lang racket
;; ==========================================================
;; Taller 2 - Programación Declarativa (Solución completa)
;; ==========================================================

;; Ejercicio 1 – Contar elementos positivos en una lista
(define (contar-positivos lst)
  (length (filter (lambda (x) (> x 0)) lst)))

;; Ejercicio 2 – Generar lista de cuadrados pares
(define (cuadrados-pares lst)
  (filter even? (map (lambda (x) (* x x)) lst)))

;; Ejercicio 3 – Calcular el factorial de un número
(define (factorial n)
  (if (<= n 1)
      1
      (* n (factorial (- n 1)))))

;; Ejercicio 4 – Elevar cada número al cubo
(define (cubos lst)
  (map (lambda (x) (* x x x)) lst))

;; Ejercicio 5 – Sumar todos los elementos impares
(define (sumar-impares lst)
  (foldl + 0 (filter odd? lst)))

;; Ejercicio 6 – Determinar si una lista contiene números negativos
(define (contiene-negativos? lst)
  (ormap (lambda (x) (< x 0)) lst))

;; Ejercicio 7 – Calcular la suma acumulada de una lista
(define (suma-acumulada lst)
  (reverse
   (foldl (lambda (x acc)
            (cons (+ x (if (null? acc) 0 (car acc))) acc))
          '()
          lst)))

;; Ejercicio 8 – Concatenar cadenas de texto en una lista
(define (concatenar-cadenas lst)
  (foldl string-append "" lst))

;; Ejercicio 9 – Generar lista con el doble de los números mayores que 5
(define (doble-mayores-5 lst)
  (map (lambda (x) (* 2 x)) (filter (lambda (x) (> x 5)) lst)))

;; Ejercicio 10 – Invertir el orden de una lista
(define (invertir-lista lst)
  (foldl (lambda (x acc) (cons x acc)) '() lst))

;; Ejercicio 11 – Crear una función que reciba una función como parámetro
(define (aplicar-funcion f lst)
  (map f lst))

;; Ejercicio 12 – Reto integrador: promedio de los números mayores a 5
(define (promedio-mayores-5 lst)
  (let* ((mayores (filter (lambda (x) (> x 5)) lst))
         (suma (foldl + 0 mayores))
         (cantidad (length mayores)))
    (if (zero? cantidad)
        0
        (/ suma cantidad))))

;; ==========================================================
;; Ejemplos de prueba
;; ==========================================================
(displayln (contar-positivos '(3 -2 7 0 -5 9)))       ; → 3
(displayln (cuadrados-pares '(1 2 3 4 5 6 7 8)))      ; → '(4 16 36 64)
(displayln (factorial 5))                             ; → 120
(displayln (cubos '(2 3 4)))                          ; → '(8 27 64)
(displayln (sumar-impares '(1 2 3 4 5 6 7)))          ; → 16
(displayln (contiene-negativos? '(5 9 -3 2)))         ; → #t
(displayln (suma-acumulada '(1 2 3 4)))               ; → '(1 3 6 10)
(displayln (concatenar-cadenas '("Hola" " " "Mundo"))) ; → "Hola Mundo"
(displayln (doble-mayores-5 '(3 6 8 2 10)))           ; → '(12 16 20)
(displayln (invertir-lista '(1 2 3 4)))               ; → '(4 3 2 1)
(displayln (aplicar-funcion (lambda (x) (* x x)) '(1 2 3 4))) ; → '(1 4 9 16)
(displayln (promedio-mayores-5 '(3 8 10 4 9 2 7)))    ; → 8.5
