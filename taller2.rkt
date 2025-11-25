; Diego Sebastian Jimenez Ariga 00182222.
#lang racket

; ejercicio 1.
(define (contarPositivos lista)
  (length (filter (lambda (x) (> x 0)) lista)))

; ejercicio 2.
(define (cuadradosPares lista)
  (map (lambda (x) (* x x))
       (filter even? lista)))

; ejercicio 3.
(define (factorial n)
  (if (= n 0)
      1
      (* n (factorial (- n 1)))))

; ejercicio 4. 
(define (cubos lista)
  (map (lambda (x) (* x x x)) lista))

; ejercicio 5.
(define (sumarImpares lista)
  (foldl + 0 (filter odd? lista)))

; ejercicio 6.
(define (hayNegativo lista)
  (ormap (lambda (x) (< x 0)) lista))

; ejercicio 7.
(define (sumaAcumulada lista)
  (reverse
   (foldl
    (lambda (x acc)
      (cons (+ x (if (null? acc) 0 (car acc))) acc))
    '()
    lista)))

; ejercicio 8.
(define (concatenarCadenas lista)
  (foldr string-append "" lista))

; ejercicio 9.
(define (doblesMayores5 lista)
  (map (lambda (x) (* 2 x))
       (filter (lambda (x) (> x 5)) lista)))

; ejercicio 10.
(define (invertir lista)
  (foldl (lambda (x acc) (cons x acc)) '() lista))

; ejercicio 11.
(define (aplicarFuncion f lista)
  (map f lista))

; ejercicio 12.
(define (promedioMayores5 lista)
  (let* ([mayores (filter (lambda (x) (> x 5)) lista)]
         [suma (foldl + 0 mayores)])
    (exact->inexact (/ suma (length mayores)))))

;; Prueba Ejercicio 1
(display "Ejercicio 1: ")
(contarPositivos '(3 -2 7 0 -5 9))

;; Prueba Ejercicio 2
(display " Ejercicio 2: ")
(cuadradosPares '(1 2 3 4 5 6 7 8))

;; Prueba Ejercicio 3
(display " Ejercicio 3: ")
(factorial 5)

;; Prueba Ejercicio 4
(display " Ejercicio 4: ")
(cubos '(2 3 4))

;; Prueba Ejercicio 5
(display " Ejercicio 5: ")
(sumarImpares '(1 2 3 4 5 6 7))

;; Prueba Ejercicio 6
(display " Ejercicio 6: ")
(hayNegativo '(5 9 -3 2)) ; Debe devolver #t

;; Prueba Ejercicio 7
(display " Ejercicio 7: ")
(sumaAcumulada '(1 2 3 4))

;; Prueba Ejercicio 8
(display " Ejercicio 8: ")
(concatenarCadenas '("Hola" " " "Mundo"))

;; Prueba Ejercicio 9
(display " Ejercicio 9: ")
(doblesMayores5 '(3 6 8 2 10))

;; Prueba Ejercicio 10
(display " Ejercicio 10: ")
(invertir '(1 2 3 4))

;; Prueba Ejercicio 11
(display " Ejercicio 11: ")
(aplicarFuncion (lambda (x) (* x x)) '(1 2 3 4))

;; Prueba Ejercicio 12
(display " Ejercicio 12: ")
(promedioMayores5 '(3 8 10 4 9 2 7))
