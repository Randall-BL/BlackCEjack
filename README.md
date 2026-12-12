# BlaCEjack

Blackjack en Racket con interfaz gráfica (`racket/gui`), escrito en estilo funcional. Tarea del curso Paradigmas de Programación, Instituto Tecnológico de Costa Rica.

> Respaldo sin historial de commits del repositorio del equipo (privado).

## Archivos

- `logica.rkt`: la lógica del juego, sin estado global. Baraja, reparto de cartas, puntaje, si un jugador sigue jugando (`seguir_jugando?`) y quién gana (`ganadores`). Todo con funciones recursivas sobre listas.
- `interfaz.rkt`: la ventana, las cartas y los turnos de hasta tres jugadores. Usa las funciones que exporta `logica.rkt` con `provide`.

## Cómo ejecutarlo

Abrir `interfaz.rkt` en DrRacket y ejecutar. Las imágenes de las cartas y el fondo deben estar junto a los archivos `.rkt`.

## Equipo

Randall Bryan Bolaños López (Randall-BL) y luisdi28.
