# INFO188 - Tarea 1: Autómata Celular 1D

Implementación en Haskell de un autómata celular elemental unidimensional con reglas de Wolfram (0 a 255) y bordes periódicos.

## Archivos del proyecto
- `Automata.hs`: define el tipo `Automata`, la lógica de evaluación de vecindades, condiciones iniciales (centrada o aleatoria) y la simulación usando la mónada `State`.
- `main.hs`: lee y valida los argumentos desde consola, inicializa el autómata y muestra cada generación.
- `Makefile`: compila el ejecutable `./prog` y limpia los archivos generados por GHC.

## Compilación y uso
Para compilar:

```bash
make