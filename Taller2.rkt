#lang racket

#|
Ejercicio 1 – Contar elementos positivos en una lista
Objetivo: Usar filter y length para determinar cuántos elementos positivos contiene
una lista.
Entrada: Entrada: '(3 -2 7 0 -5 9).
Salida esperada: Salida esperada: 3 elementos positivos.
Ponderaje: 5 %
|#

(define (contar-positivos lst)
  (length (filter (lambda (x) (> x 0)) lst)))

(define lista '(3 -2 7 0 -5 9))

(display "1) Cantidad de elementos positivos: ")
(display (contar-positivos lista))
(display " elementos positivos.")
(newline)

#|
Ejercicio 2 – Generar lista de cuadrados pares
Objetivo: Practicar map y filter aplicados secuencialmente.
Entrada: Entrada: '(1 2 3 4 5 6 7 8).
Salida esperada: Salida esperada: '(4 16 36 64).
Ponderaje: 5 %
|#

(define (cuadrados-pares lst)
  (map (lambda (x) (* x x))
       (filter even? lst)))

(define lista2 '(1 2 3 4 5 6 7 8))

(display "Lista de cuadrados pares: ")
(display (cuadrados-pares lista2))
(newline)

#|
Ejercicio 3 – Calcular el factorial de un número
Objetivo: Implementar recursión simple en Racket.
Entrada: Entrada: n = 5.
Salida esperada: Salida esperada: 120.
Ponderaje: 5 %
|#

(define (factorial n)
  (if (= n 0)
      1
      (* n (factorial (- n 1)))))

(define n 5)

(display "3) El factorial de ")
(display n)
(display " es: ")
(display (factorial n))
(newline)

#|
Ejercicio 4 – Elevar cada número al cubo
Objetivo: Aplicar funciones lambda dentro de map.
Entrada: Entrada: '(2 3 4).
Salida esperada: Salida esperada: '(8 27 64).
Ponderaje: 5 %
|#

(define lista3 '(2 3 4))

(define lista-cubos
  (map (lambda (x) (* x x x)) lista3))

(display "4) Lista de cubos: ")
(display lista-cubos)
(newline)

#|
Ejercicio 5 – Sumar todos los elementos impares
Objetivo: Usar filter y foldl combinados para obtener una suma condicional.
Entrada: Entrada: '(1 2 3 4 5 6 7).
Salida esperada: Salida esperada: 16.
Ponderaje: 5 %
|#

(define (suma-impares lst)
  (define impares (filter (lambda (x) (= (remainder x 2) 1)) lst))
  (foldl (lambda (x acc) (+ x acc)) 0 impares))

(define lista4 '(1 2 3 4 5 6 7))

(display "5) La suma de los elementos impares es: ")
(display (suma-impares lista4))
(newline)

#|
Ejercicio 6 – Determinar si una lista contiene números negativos
Objetivo: Usar any oormap con una función lambda para verificar condiciones.
Entrada: Entrada: '(5 9 -3 2).
Salida esperada: Salida esperada: #t (contiene negativos).
Ponderaje: 8 %
|#

(define (contiene-negativos? lst)
  (ormap (lambda (x) (< x 0)) lst))

(define lista5 '(5 9 -3 2))

(display "6) ¿La lista contiene números negativos?: ")
(display (contiene-negativos? lista5))
(display " (contiene negativos)")
(newline)

#|
Ejercicio 7 – Calcular la suma acumulada de una lista
Objetivo: Reforzar el uso de foldl para crear acumuladores personalizados.
Entrada: Entrada: '(1 2 3 4).
Salida esperada: Salida esperada: '(1 3 6 10).
Ponderaje: 8 %
|#

(define (suma-acumulada lst)
  (reverse
   (foldl
    (lambda (x acc)
      (cons (+ x (if (null? acc) 0 (car acc))) acc))
    '()  
    lst)))

(define lista6 '(1 2 3 4))

(display "7) Suma acumulada: ")
(display (suma-acumulada lista6))
(newline)

#|
Ejercicio 8 – Concatenar cadenas de texto en una lista
Objetivo: Practicar foldl con operaciones sobre cadenas.
Entrada: Entrada: '("Hola" " " "Mundo").
Salida esperada: Salida esperada: "Hola Mundo".
Ponderaje: 8 %
|#

(define (concatenar-cadenas lst)
  (foldl (lambda (x acc)
           (string-append acc x))  
         ""                        
         lst))

(define lista7 '("Hola" " " "Mundo"))

(display "8) Concatenación de cadenas: ")
(display (concatenar-cadenas lista7))
(newline)

#|
Ejercicio 9 – Generar lista con el doble de los números mayores que 5
Objetivo: Combinar map y filter con condiciones lógicas.
Entrada: Entrada: '(3 6 8 2 10).
Salida esperada: Salida esperada: '(12 16 20).
Ponderaje: 8 %
|#

(define (dobles-mayores-que-5 lst)
  (map (lambda (x) (* 2 x))
       (filter (lambda (x) (> x 5)) lst)))

(define lista8 '(3 6 8 2 10))

(display "9) Lista con el doble de los números mayores que 5: ")
(display (dobles-mayores-que-5 lista8))
(newline)

#|
Ejercicio 10 – Invertir el orden de una lista
Objetivo: Usar foldl o recursión para invertir el orden de los elementos.
Entrada: Entrada: '(1 2 3 4).
Salida esperada: Salida esperada: '(4 3 2 1).
Ponderaje: 8 %
|#

(define (invertir-lista lst)
  (foldl (lambda (x acc) (cons x acc))
         '()  
         lst))

(define lista9 '(1 2 3 4))

(display "10) Lista invertida: ")
(display (invertir-lista lista9))
(newline)

#|
Ejercicio 11 – Crear una función que reciba una función como parámetro
Objetivo: Comprender la naturaleza de las funciones de orden superior.
Entrada: Entrada: Función cuadrado y lista '(1 2 3 4).
Salida esperada: Salida esperada: '(1 4 9 16).
Ponderaje: 10 %
|#
(define (cuadrado x)
  (* x x))

(define (aplicar-funcion f lst)
  (map f lst))

(define lista10 '(1 2 3 4))

(display "11) Resultado aplicando cuadrado a la lista: ")
(display (aplicar-funcion cuadrado lista10))
(newline)

#|
Ejercicio 12 – Reto integrador: combinar múltiples funciones
Objetivo: Usar map, filter y foldl en un mismo programa para calcular el promedio de
los números mayores a 5 en una lista.
Entrada: Entrada: '(3 8 10 4 9 2 7).
Salida esperada: Salida esperada: 8.5.
Ponderaje: 25 %
|#


(define (promedio-mayores-que-5 lst)
  (let* ((mayores-que-5 (filter (lambda (x) (> x 5)) lst))  
         (suma (foldl + 0 mayores-que-5))                  
         (cantidad (length mayores-que-5)))                
    (if (> cantidad 0)
        (/ (exact->inexact suma) (exact->inexact cantidad))  ; convertir a decimal
        0)))                                              

(define lista11 '(3 8 10 4 9 2 7))

(display "12) Promedio de números mayores a 5: ")
(display (promedio-mayores-que-5 lista11))
(newline)