#lang racket/gui

;;Se utiliza require puesto que, nesitamos importar de otro modulo. 

(require "logica.rkt")

;;Se define las variables

(define background (make-object bitmap% "fondo.png"))
(define jugando 1)
(define turno 1)
(define baraja '())
(define juego '())
(define strings_resultados '("" "" ""))
(define nombre_jugadores '("" "" ""))
(define extras 0)

#|
Se define el marco principal y sus elementos

Se define un marco no ajstable de 1920x1040
|#

(define marco (new frame%
                   [label "BlackCEJack"]
                   [width 1080]
                   [height 540]
                   [style '(no-resize-border)]
                   ))

;;Mensaje sobre el marco
(define mensaje (new message% [parent marco]
                     [label "Bienvenido"]
                     [auto-resize #t]))

;;Define un lienzo de 1920x900 en el marco
(define lienzo (new canvas% [parent marco]
             [min-width 1080]	 
   	     [min-height 540]
             [paint-callback
              (lambda (lienzo dc)
                (send dc draw-bitmap background 0 0))]))

;;Define un panel para contener los botones, y los botones de la interfaz
(define panel (new horizontal-panel%
                   [parent marco]
                   [alignment '(center bottom)]
                   [vert-margin 0]))
(new button% [parent panel]
             [min-width 100]	 
   	     [min-height 50]
             [label "Plantarme"]
             [callback (lambda (button event)
                         (siguiente_turno))])
(new button% [parent panel]
             [min-width 100]	 
   	     [min-height 50]
             [label "Solicitar"]
             [callback (lambda (button event)
                         (define actualizar_juego (dibujar_carta turno (append (list baraja) juego)))
                         (set! juego (resto actualizar_juego))
                         (set! baraja (primero actualizar_juego))
                         (mostrar_carta (list-ref (cartas_jugador turno) (- (length (cartas_jugador turno)) 1) ) turno (length (cartas_jugador turno)))
                         (cond
                              [(seguir_jugando? (cartas_jugador turno))]
                              [else (siguiente_turno)]))])

#|
Funciones principales que manejan el funcionamiento de la interfaz

Parametros: Recibe 3 strings con los nombres de los jugadores
Retorno: Llama a mostrar_cartas que muestra las cartas iniviales en la interfaz

Comienza el juego. Pide a la logica que arme la partida inicial
|#

(define (iniciar_juego j1 j2 j3)
  (define nuevo_juego '())
  (cond
       [(and (equal? j2 "") (equal? j3 "")(equal? j1 "")) (send jugadores show #t)]
       [(and (equal? j2 "") (equal? j3 "")) (set! nuevo_juego (bCEj (list j1))) (set! jugando 1) (set! nombre_jugadores (list j1))]
       [(and (equal? j1 "") (equal? j3 "")) (set! nuevo_juego (bCEj (list j2))) (set! jugando 1) (set! nombre_jugadores (list j2))]
       [(and (equal? j1 "") (equal? j2 "")) (set! nuevo_juego (bCEj (list j3))) (set! jugando 1) (set! nombre_jugadores (list j3))]
       [(equal? j3 "") (set! nuevo_juego (bCEj (list j1 j2))) (set! jugando 2) (set! nombre_jugadores (list j1 j2))]
       [(equal? j1 "") (set! nuevo_juego (bCEj (list j2 j3))) (set! jugando 2) (set! nombre_jugadores (list j2 j3))]
       [(equal? j2 "") (set! nuevo_juego (bCEj (list j1 j3))) (set! jugando 2) (set! nombre_jugadores (list j1 j3))]
       [else(set! nuevo_juego (bCEj (list j1 j2 j3))) (set! jugando 3) (set! nombre_jugadores (list j1 j2 j3))])
  (set! baraja (primero nuevo_juego))
  (set! juego (resto nuevo_juego))
  (mostrar_cartas juego 0)
  (cond
    ((not(seguir_jugando? (cartas_jugador turno))) (siguiente_turno) )))

#|
Funcion recursiva que muestra los pares iniciales de cartas de los jugadores
Parametros: Las cartas de un jugador y un numero para referenciarlo
Retorno: Llama a setear_par para mostrar los pares de cartas iniciales
|#

(define (mostrar_cartas cartas jugador)
  (cond [(null? cartas) (send mensaje set-label (string-append "En turno: " (primero nombre_jugadores)))]
        [else (setear_par (primero cartas) jugador) (mostrar_cartas (resto cartas) (+ jugador 1))]))

#|
Funcion que muestra los pares iniciales de cartas de los jugadores 
Parametros: Las cartas de un jugador y un numero para referenciarlo
Retorno: Llama a mostrar_cartas para mostrar cada carta inicial
|#

(define (setear_par cartas jugador)
  (mostrar_carta (primero cartas) jugador 1)
  (cond
    [(= jugador 1) (mostrar_carta (segundo cartas) 1 2)]
    [else (mostrar_carta 0 jugador 2)]))

#|
Funcion que crea el bitmap de la imagen de la carta y lo coloca eb su posicion en el lienzo
Parametros: Una carta, un jugador y la posicion donde va la carta
Retorno: Muestra la carta en la interfaz
|#

(define (mostrar_carta carta jugador pos)
  (define pic '())
  (define x 0)
  (define y 0)
  (cond
    ;;Cuando la carta esta oculta
    [(= carta 0) (set! pic (make-object bitmap% "cartas/atras.png"))]
    ;; Cartas del As
    [(= carta 11) (set! pic (make-object bitmap% "cartas/Ab.png"))]
    [(= carta 12) (set! pic (make-object bitmap% "cartas/Ac.png"))]
    [(= carta 13) (set! pic (make-object bitmap% "cartas/Ao.png"))]
    [(= carta 14) (set! pic (make-object bitmap% "cartas/At.png"))]
    ;;Cartas del 2
    [(= carta 21) (set! pic (make-object bitmap% "cartas/2b.png"))]
    [(= carta 22) (set! pic (make-object bitmap% "cartas/2c.png"))]
    [(= carta 23) (set! pic (make-object bitmap% "cartas/2o.png"))]
    [(= carta 24) (set! pic (make-object bitmap% "cartas/2t.png"))]
    ;;Cartas del 3
    [(= carta 31) (set! pic (make-object bitmap% "cartas/3b.png"))]
    [(= carta 32) (set! pic (make-object bitmap% "cartas/3c.png"))]
    [(= carta 33) (set! pic (make-object bitmap% "cartas/3o.png"))]
    [(= carta 34) (set! pic (make-object bitmap% "cartas/3t.png"))]
    ;;Cartas del 4
    [(= carta 41) (set! pic (make-object bitmap% "cartas/4b.png"))]
    [(= carta 42) (set! pic (make-object bitmap% "cartas/4c.png"))]
    [(= carta 43) (set! pic (make-object bitmap% "cartas/4o.png"))]
    [(= carta 44) (set! pic (make-object bitmap% "cartas/4t.png"))]
    ;;Cartas del 5
    [(= carta 51) (set! pic (make-object bitmap% "cartas/5b.png"))]
    [(= carta 52) (set! pic (make-object bitmap% "cartas/5c.png"))]
    [(= carta 53) (set! pic (make-object bitmap% "cartas/5o.png"))]
    [(= carta 54) (set! pic (make-object bitmap% "cartas/5t.png"))]
    ;;Cartas del 6
    [(= carta 61) (set! pic (make-object bitmap% "cartas/6b.png"))]
    [(= carta 62) (set! pic (make-object bitmap% "cartas/6c.png"))]
    [(= carta 63) (set! pic (make-object bitmap% "cartas/6o.png"))]
    [(= carta 64) (set! pic (make-object bitmap% "cartas/6t.png"))]
    ;;Cartas del 7
    [(= carta 71) (set! pic (make-object bitmap% "cartas/7b.png"))]
    [(= carta 72) (set! pic (make-object bitmap% "cartas/7c.png"))]
    [(= carta 73) (set! pic (make-object bitmap% "cartas/7o.png"))]
    [(= carta 74) (set! pic (make-object bitmap% "cartas/7t.png"))]
    ;;Cartas del 8
    [(= carta 81) (set! pic (make-object bitmap% "cartas/8b.png"))]
    [(= carta 82) (set! pic (make-object bitmap% "cartas/8c.png"))]
    [(= carta 83) (set! pic (make-object bitmap% "cartas/8o.png"))]
    [(= carta 84) (set! pic (make-object bitmap% "cartas/8t.png"))]
    ;;Cartas del 9
    [(= carta 91) (set! pic (make-object bitmap% "cartas/9b.png"))]
    [(= carta 92) (set! pic (make-object bitmap% "cartas/9c.png"))]
    [(= carta 93) (set! pic (make-object bitmap% "cartas/9o.png"))]
    [(= carta 94) (set! pic (make-object bitmap% "cartas/9t.png"))]
    ;;Cartas del 10
    [(= carta 101) (set! pic (make-object bitmap% "cartas/10b.png"))]
    [(= carta 102) (set! pic (make-object bitmap% "cartas/10c.png"))]
    [(= carta 103) (set! pic (make-object bitmap% "cartas/10o.png"))]
    [(= carta 104) (set! pic (make-object bitmap% "cartas/10t.png"))]
    ;;Cartas de la J
    [(= carta 111) (set! pic (make-object bitmap% "cartas/Jb.png"))]
    [(= carta 112) (set! pic (make-object bitmap% "cartas/Jc.png"))]
    [(= carta 113) (set! pic (make-object bitmap% "cartas/Jo.png"))]
    [(= carta 114) (set! pic (make-object bitmap% "cartas/Jt.png"))]
    ;;Cartas de la Q
    [(= carta 121) (set! pic (make-object bitmap% "cartas/Qb.png"))]
    [(= carta 122) (set! pic (make-object bitmap% "cartas/Qc.png"))]
    [(= carta 123) (set! pic (make-object bitmap% "cartas/Qo.png"))]
    [(= carta 124) (set! pic (make-object bitmap% "cartas/Qt.png"))]
    ;;Cartas de la K
    [(= carta 131) (set! pic (make-object bitmap% "cartas/Kb.png"))]
    [(= carta 132) (set! pic (make-object bitmap% "cartas/Kc.png"))]
    [(= carta 133) (set! pic (make-object bitmap% "cartas/Ko.png"))]
    [(= carta 134) (set! pic (make-object bitmap% "cartas/Kt.png"))])

  ;pos
  (cond
    [(= jugador 0)
     {cond
       [(= pos 1) (set! x 165) (set! y 34)]
       [(= pos 2) (set! x 358) (set! y 34)]
       [(= pos 3) (set! x 555) (set! y 34)]
       [else (set! x (+ 748 (* 90 extras))) (set! y 32) (set! extras (+ extras 1))]}]
    [(= jugador 1)
     {cond
       [(= pos 1) (set! x 94) (set! y 390)]
       [(= pos 2) (set! x 215) (set! y 390)]
       [else (set! x (+ 130 (* 90 extras))) (set! y 245) (set! extras (+ extras 1))]}]
    [(= jugador 2)
     {cond
       [(= pos 1) (set! x 403) (set! y 390)]
       [(= pos 2) (set! x 521) (set! y 390)]
       [else (set! x (+ 442 (* 90 extras))) (set! y 242) (set! extras (+ extras 1))]}]
    [(= jugador 3)
     {cond
       [(= pos 1) (set! x 723) (set! y 390)]
       [(= pos 2) (set! x 841) (set! y 390)]
       [else (set! x (+ 766 (* 90 extras))) (set! y 242) (set! extras (+ extras 1))]}])
  (send (send lienzo get-dc) draw-bitmap pic x y)
  (sleep 0.4))

#|
Funcion que retorna las cartas de un jugador o del Crupier
Parametros: Recibe un numero de 0 a 3
Retorno: Una lista con las cartas del jugador
|#

(define (cartas_jugador jugador)
  (cond
    [(= jugador 0) (car juego)]
    [(= jugador 1) (cadr juego)]
    [(= jugador 2) (caddr juego)]
    [(= jugador 3)(car(cdddr juego))]))

#|
Funcion que se ejecuta cuando se pasa al siguiente turno. Eevalua si el juego ebe dde terminar o continuar
Parametros: No recibe
Retorno: Llama a terminar_juego o cambia el turno
|#

(define (siguiente_turno)
  (cond
    [(= jugando 1) (send mensaje set-label "Gracias por jugar") (terminar_juego)]
    [(and (= jugando 2) (= turno 1)) (send mensaje set-label (string-append "Jugando: " (segundo nombre_jugadores))) (set! turno 2) (mostrar_carta(segundo (cartas_jugador 2)) 2 2)]
    [(and (= jugando 2) (= turno 2)) (send mensaje set-label "Gracias por jugar") (terminar_juego)]
    [(and (= jugando 3) (= turno 1)) (send mensaje set-label (string-append "Jugando: " (segundo nombre_jugadores))) (set! turno 2) (mostrar_carta(segundo (cartas_jugador 2)) 2 2)]
    [(and (= jugando 3) (= turno 2)) (send mensaje set-label (string-append "Jugando: " (tercero nombre_jugadores))) (set! turno 3) (mostrar_carta(segundo (cartas_jugador 3)) 3 2)]
    [(and (= jugando 3) (= turno 3)) (send mensaje set-label "Gracias por jugar") (terminar_juego)])
  (set! extras 0) (cond
                     [(and (not (null? (resto juego))) (not (seguir_jugando? (cartas_jugador turno)))) (siguiente_turno)]))
    
#|
Funcion que se llama para verificar que la partida ha terminado
Parametros: No recibe
Retorno: Termina la partida y muestra la ventana de resultados
|#

(define (terminar_juego)
  (set! extras 0)
  (mostrar_crupier (resto (cartas_jugador 0)) 2)
  (set! strings_resultados (ganadores juego))
  (send resultado0 set-label (primero strings_resultados))
  (send resultado1 set-label (string-append (string-append (primero nombre_jugadores) " ") (segundo strings_resultados)))
  (cond
    [(= jugando 2) (send resultado2 set-label (string-append (string-append (segundo nombre_jugadores) " ") (tercero strings_resultados)))]
    [(= jugando 3) (send resultado2 set-label (string-append (string-append (segundo nombre_jugadores) " ") (tercero strings_resultados)))
                   (send resultado3 set-label (string-append (string-append (tercero nombre_jugadores) " ") (tercero (resto strings_resultados))))])
  (send resultados show #t))

#|
Funcion recursiva que llama a mostrar_carta para mostar todas las cartas del crupier
Parametros: Una lista con las carta del crupier y la posicion donde va la primer carta de la lista
Retorno: Mostrar las cartas del crupier
|#

(define (mostrar_crupier cartas pos)
  (cond
    [(null? cartas)]
    [else (mostrar_carta (primero cartas) 0 pos) (mostrar_crupier (resto cartas) (+ pos 1))]))

#|
Definición de las ventanas auxiliares

Definición de un cuadro de dialogo con cuadros de texto para tomar los nombres de los jugadores al inciar una partida
|#

(define jugadores (new dialog% (label "Jugadores")))
(define j1 (new text-field% [parent jugadores] [label "Jugador 1"]))
(define j2 (new text-field% [parent jugadores] [label "Jugador 2"]))
(define j3 (new text-field% [parent jugadores] [label "Jugador 3"]))
(new button% [parent jugadores]
     [label "Continuar"]
     [callback (lambda (button event)
                 (send jugadores show #f)
                 (iniciar_juego (send j1 get-value) (send j2 get-value) (send j3 get-value)))])

;Definición de un cuadro de dialogo para mostrar los resultados de los jugadores al terminar una partida

(define resultados (new dialog% (label "Resultados")))
(define resultado0 (new message% [parent resultados]
                        [label ""]
                        [auto-resize #t]))
(define resultado1 (new message% [parent resultados]
                        [label ""]
                        [auto-resize #t]))
(define resultado2 (new message% [parent resultados]
                        [label ""]
                        [auto-resize #t]))
(define resultado3 (new message% [parent resultados]
                        [label ""]
                        [auto-resize #t]))                                 
(new button% [parent resultados]
     [label "Jugar de Nuevo"]
     [callback (lambda (button event)
                 (send resultados show #f)
                 (send (send lienzo get-dc) clear)
                 (send (send lienzo get-dc) draw-bitmap background 0 0)
                 (send mensaje set-label "Bienvenid@")
                 (set! jugando 1)
                 (set! turno 1)
                 (set! baraja '())
                 (set! juego '())
                 (set! strings_resultados '())
                 (send resultado1 set-label " ")
                 (send resultado2 set-label " ")
                 (send resultado3 set-label " ")
                 (set! nombre_jugadores '())
                 (send jugadores show #t)
                 )])

(send marco show #t)
(send jugadores show #t)
