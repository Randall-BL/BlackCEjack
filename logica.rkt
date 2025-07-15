#lang racket

#|
Funciones logicas que necesita la interfaz para su correcto funcionamiento

Se utiliza provide ya que por defecto, todos las definiciones de un modulo son privadas para el modulo
La forma "provide" especifica las definiciones que deben estar habilitadas donde se requiera el modulo
|#

(provide dibujar_carta)
(provide seguir_jugando?)
(provide ganadores)
(provide bCEj)
(provide primero)
(provide resto)
(provide segundo)
(provide tercero)

;;Funciones del procesamiento de listas

;;Regresa como valor el primer elemento de una lista
(define (primero list)
  (car list))
;;Regresa una lista que contiene todos los elementos excepto el primero
(define (resto list)
  (cdr list))
;;Obtiene el segundo elemento de una lista
(define (segundo list)
  (cadr list))
;;Obiene el tercer elemento de una lista
(define (tercero list)
  (caddr list))

#|
Funcion que elimina el ultimo elemento de una lista
Parametros: Una lista
Retorno: La lista sin el ultimo elemento
|#

[define (eliminar_ultimo_ele lista)
  (reverse (resto (reverse lista)))]

#|
Funcion que retorna el ultimo elemento de una lista
Parametros: Una lista
Retorno: El ultimo elemento de la lista
|#

[define (obtener_ultimo_ele lista)
  (primero (reverse lista))]

#|
Funcion que reemplaza el elemento en la posicion dada con el elemento dado en una lista
Parametros: Numero entero (posicion de la lista), un elemento y una lista
Retorno: La lista con el elemento dado en la posicion especificada
|#

[define (reemplazar index ele lista)
  (cond ((<= (length lista) index) lista)
        ((equal? index 0) (append (list ele) (resto lista)))
        (else (append (list (car lista)) (reemplazar (- index 1) ele (resto lista)))))]

#|
Funciones principales que interactuan con la interfaz directamemte

Funcion para iniciar el juego de Blackjack
Parametros: Una lista de strings con los nombres de los jugadores
Retorno: Una lista que contiene las cartas, una lista con el juego del crupier y las listas con las 2 cartas inicilaes de los jugadores
|#

[define (bCEj jugadores)
  (reverse (bCEj_aux jugadores (obtener_baraja_total)))]
[define (bCEj_aux jugadores baraja)
  (cond ((null? jugadores) (append (crupier baraja)))
        (else (cons (primero (dibujar_cartas 2 baraja)) (bCEj_aux (resto jugadores) (segundo (dibujar_cartas 2 baraja))))))]

#|
Funcion que valida si el jugador puede seguir pidiendo cartas
Parametros: Una lista con las cartas del jugador
Retorno: #t si la suma de las cartas es menor a 21 y #f si es mayor o igual a 21
|#

[define (seguir_jugando? mano)
  (cond ((>= (sumar_cartas mano) 21) #f)
        (else #t))]

#|
Funcion que controla el que los jugadores pidan cartas
Parametros: El numero de jugador que está splocitando una carta y una lista con el juego completo: ((mazo) (cartas del crupier) (cartas J1) ...)
Retorno: La lista con el juego completo pero le agrega una carta más al jugador especificado (el que solicito la carta), y remueve esa carta de la lista del mazo
|#

[define (dibujar_carta jugador juego)
  (reemplazar 0 (segundo (dibujar_cartas 1 (primero juego))) (reemplazar (+ jugador 1) (append (list-ref juego (+ jugador 1)) (primero (dibujar_cartas 1 (primero juego)))) juego))]

#|
Funcion que determina la condicion final de cada jugador (Es decir, si gano, perdio, empato, Blackjack, o Blackjack del crupier)
Parametros: Una lista con el juego completo: ((mazo) (cartas del crupier) (cartas J1) ...)
Retorno: Una lista de strings con la condicion de cada jugador ("Gano" "Empate" "Perdio)
|#

[define (ganadores juego)
  (append (resultado "Crupier" (sumar_cartas (primero juego))) (ganadores_aux (primero juego) (cdr juego)))]
[define (ganadores_aux crupier jugadores)
  (cond ((null? jugadores) '())
        ;;El jugador tiene blackjack
        ((blackjack? (primero jugadores)) (append (list "BlackJack") (ganadores_aux crupier (resto jugadores))))
        ;;El crupier tiene blackjack
        ((blackjack? crupier) (append (list "Perdida ante un Backjack del Crupier") (ganadores_aux crupier (resto jugadores))))
        ((perdio? crupier (primero jugadores)) (append (resultado "perdió" (sumar_cartas (primero jugadores))) (ganadores_aux crupier (resto jugadores))))
        ((gano? crupier (primero jugadores)) (append (resultado "ganó" (sumar_cartas (primero jugadores))) (ganadores_aux crupier (resto jugadores))))
        ((empate? crupier (primero jugadores)) (append (resultado "empató" (sumar_cartas (primero jugadores))) (ganadores_aux crupier (resto jugadores))))
        (else (append (resultado "ganó" (sumar_cartas (primero jugadores))) (ganadores_aux crupier (resto jugadores)))))]


#|
Funcion que arma la condición del jugador con sus puntos
Parametros: Un string con la condicion final y un numero con sus puntos
Retorno: Una lista con el string armado
|#

(define (resultado condicion puntos)
  (list (string-append condicion " con " (number->string puntos) " puntos")))

#|
Funciones secundarias que utilizan las funciones principales

Funcion que retorna el mazo completo de cartas en orden aleaotorio
Parametros: No recibe
Retorno: Una lista con 52 numero enteris que representan todas las cartas del mazo
|#

[define (obtener_baraja_total)
  (shuffle '(11 12 13 14 21 22 23 24
                31 32 33 34 41 42 43 44
                51 52 53 54 61 62 63 64
                71 72 73 74 81 82 83 84
                91 92 93 94 101 102 103 104
                111 112 113 114 121 122 123 124
                131 132 133 134))]

#|
Funcion para saber si el jugador perdio
Parametros: Una lista con las cartas del crupier y una lista con las cartas del jugador
Retorno: #t si el jugador perdio y #f de lo contrario
|#

[define (perdio? crupier jugador)
  (cond((or (and (not (seguir_jugando? jugador))
       (not (equal? (sumar_cartas jugador) 21)))
       (and (or (seguir_jugando? crupier) (equal? (sumar_cartas crupier) 21))
            (< (sumar_cartas jugador) (sumar_cartas crupier)))) #t)
  (else #f))]

#|
Funcion para saber si el jugador empato con el crupier
Parametros: Una lista con las cartas del crupier y una lista con las cartas del jugador
Retorno: #t si hubo un empate y #f de lo contrario
|#

[define (empate? crupier jugador)
  (cond((= (sumar_cartas jugador) (sumar_cartas crupier)) #t)
  (else #f))]

#|
Funcion para saber si el jugador gana
Parametros: Una lista con las cartas del crupier y una lista con las cartas del jugador
Retorno: #t si el jugador gana y #f de lo contrario
|#

[define (gano? crupier jugador)
  (cond((and (not (seguir_jugando? crupier)) (not (equal? (sumar_cartas crupier) 21))) #t)
  (else #f))]

#|
Funcion que retorna las cartas del juego completo del crupier
Parametros: La baraja con la que juega el crupier
Retorno: Una lista con las cartas del crupier y el mazo sin las cartas del crupier 
|#

[define (crupier baraja)
  (crupier_aux (primero (dibujar_cartas 2 baraja)) (segundo (dibujar_cartas 2 baraja)))]
[define (crupier_aux mano baraja)
  (cond ((and (<= (sumar_cartas mano) 16) (seguir_jugando? mano)) (crupier_aux (append mano (primero (dibujar_cartas 1 baraja))) (obtener_ultimo_ele (dibujar_cartas 1 baraja))))
        (else (list mano baraja)))]

#|
Funcion para sacar cierta cantidad de cartas de una baraja
Parametros: Un numero entero (cantidad de cartas) y una lista con la baraja
Retorno: Una lista que contiene una lista de las cartas que se sacaron y una lista del mazo sin las cartas
|#

[define (dibujar_cartas num baraja)
  (list (eliminar_ultimo_ele(dibujar_cartas_aux num baraja)) (obtener_ultimo_ele (dibujar_cartas_aux num baraja)))]
[define (dibujar_cartas_aux num baraja)
  (cond ((equal? num 0) (list baraja))
        (else (append (list (primero baraja)) (dibujar_cartas_aux (- num 1) (resto baraja)))))]

#|
Funcion que reemplaza el valor de un As de 11 a 1
Parametros: Una lista de cartas
Retorno: La misma lista con un As que vale 1
|#

[define (reemplazar_valor_as mano)
  (cond ((null? mano) '())
        ((as? (primero mano)) (append (list 11.1) (resto mano)))
        (else (append (list (primero mano)) (reemplazar_valor_as (resto mano)))))]
  
#|
Funcion para determinar el valor numerico de una carta
Parametros: El numero que representa la carta
Retorno: El valor numerico de dicha carta
|#

[define (obtener_valor_carta carta)
  (cond ((<= 111 carta) 10)
        ((as? carta) 11)
        (else (obtener_valor_carta_aux carta)))]
[define (obtener_valor_carta_aux carta)
  (inexact->exact(round(/ carta 10)))]

#|
Funcion que determina si una carta es un As
Parametros: El numero que representa la carta
Retorno: #t si representa un As con valor de 11 y #f si es otra carta
|#

[define (as? carta)
  (cond ((and (>= carta 11)
              (<= carta 14) (integer? carta)) #t)
        (else #f))]

#|
Funcion que determina si una carta representa un valor numerico de 10
Parametros: El numero que representa la carta
Retorno: #t si representa un valor numerico de 11 y #f si es otra carta
|#

[define (diez? carta)
  (cond ((equal? (obtener_valor_carta carta) 10) #t)
        (else #f))]

#|
Funcion que determina si las cartas son un Blackjack
Parametros: Una lista con las cartas
Retorno: #t si se formo un Blackjacvk y #f en el caso contrario
|#

[define (blackjack? cartas)
  (cond ((and (equal? (length cartas) 2)
                      (or (and (diez? (primero cartas)) (as? (segundo cartas)))
                          (and (as? (primero cartas)) (diez? (segundo cartas))))) #t)
        (else #f))]

#|
Funcion que determina si en las cartas hay un As
Parametros: Una lista con las cartas
Retorno: #t si se tiene al menos un As y #f en el caso contrario
|#

[define (tiene_as? mano)
  (cond ((null? mano) #f)
        ((as? (primero mano)) #t)
        (else (tiene_as? (resto mano))))]

#|
Funcion que suma las cartas de una mano
Parametros: Una lista con las cartas
Retorno: La suma de dichas cartas, en el caso de que contenga un As y se pase de 21, cambia automaticamente su valor
|#

[define (sumar_cartas mano)
  (cond ((and (tiene_as? mano) (> (sumar_cartas_aux mano) 21)) (sumar_cartas (reemplazar_valor_as mano)))
        (else (sumar_cartas_aux mano)))]
[define (sumar_cartas_aux mano)
  (cond ((null? mano) 0)
        (else (+ (obtener_valor_carta (primero mano)) (sumar_cartas_aux (resto mano)))))]