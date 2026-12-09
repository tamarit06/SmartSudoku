# SmartSudoku: Sistema inteligente para la generación y resolución de Sudokus mediante programación declarativa

Asignatura: Programación Declarativa · Lenguaje principal: Haskell · Fecha de entrega: 11 de diciembre de 2026

## 1. Introducción

SmartSudoku es una aplicación que genera, evalúa y resuelve tableros de Sudoku clásico 9×9 aplicando técnicas de programación declarativa. El sistema no es solo un juego: es un sistema de búsqueda y generación de problemas basado en restricciones.

La palabra «inteligente» se refiere aquí a un sistema de búsqueda y razonamiento basado en restricciones, no a aprendizaje automático. El componente inteligente es un algoritmo que toma decisiones, explora alternativas, retrocede cuando una decisión falla y evalúa los resultados con un solucionador lógico.

## 2. Objetivos

### 2.1. Objetivo general

Desarrollar una aplicación en Haskell capaz de generar, evaluar y resolver tableros de Sudoku, garantizando que los tableros generados tengan solución única y que su dificultad se determine por el razonamiento lógico necesario para resolverlos.

### 2.2. Objetivos específicos

- Representar y validar tableros de Sudoku mediante tipos de datos inmutables y funciones puras.
- Resolver tableros mediante búsqueda recursiva con backtracking y la heurística MRV.
- Mostrar paso a paso las decisiones del algoritmo y sus retrocesos.
- Generar tableros completos válidos y eliminar pistas conservando la solución única.
- Evaluar la dificultad según las técnicas lógicas necesarias y generar Sudokus de nivel Fácil, Medio y Difícil.
- Ofrecer una interfaz de consola funcional que reutilice el núcleo sin duplicar lógica.

## 3. Funcionalidades

1. Resolver un Sudoku: recibe un tablero y encuentra una solución válida mediante backtracking.
2. Resolver paso a paso: muestra la casilla elegida, los candidatos, el número probado y los retrocesos.
3. Generar Sudokus: construye tableros completos, elimina pistas y verifica la solución única.
4. Generar por dificultad: produce Sudokus Fácil, Medio y Difícil según las técnicas que necesite el evaluador.
5. Comprobar un tablero: valida filas, columnas y bloques.

Son ampliaciones, una vez completado lo esencial: el nivel Experto, la interfaz gráfica y el modo de optimización con casillas puntuadas, que busca maximizar la puntuación total del tablero resuelto.

## 4. Declaración de uso de inteligencia artificial

De acuerdo con las normas de integridad académica de la asignatura, se declara el uso de herramientas de inteligencia artificial generativa durante la realización del proyecto.

**Herramientas utilizadas:** \[ChatGPT (OpenAI)\] y \[Claude (Anthropic)\].

**Finalidad y alcance del uso:**

1. **Planificación del proyecto.** El plan de desarrollo (hitos, fechas del 26 de noviembre al 10 de diciembre de 2026, tareas, criterios de aceptación, prioridades y estructura de la demostración) fue elaborado con la asistencia de una IA a partir de los requisitos del proyecto y de la especificación Smart Sudoku v1.0. El plan fue revisado y adaptado por el autor.
2. **Redacción e investigación de los criterios de generación de tableros.** La IA se utilizó como apoyo para investigar y redactar los criterios de generación: validez, unicidad de la solución, eliminación de pistas con comprobación de unicidad, y clasificación de la dificultad según la técnica lógica más avanzada requerida y no solo según la cantidad de pistas.
3. &#91;Opcional\] Apoyo en la explicación de conceptos, la revisión de la redacción de la documentación o la depuración de código.

**Responsabilidad del autor:** las propuestas de la IA se usaron como material de apoyo y no como resultado final.  El autor comprende el contenido entregado y se responsabiliza de su exactitud.

**Limitaciones:** los criterios y puntuaciones de dificultad son valores iniciales que deben calibrarse experimentalmente. La IA puede cometer errores, por lo que los criterios se contrastaron con \[fuentes / pruebas propias\].

## 5. Criterios para la generación de tableros

El sistema sigue un enfoque de generación y evaluación: se genera un tablero candidato, se comprueba su validez y unicidad, se evalúa su dificultad con un solucionador lógico, se compara con el nivel pedido y se acepta o rechaza.

### 5.1. Validez

Un tablero válido cumple tres restricciones:

- R1: ningún número se repite en una fila.
- R2: ningún número se repite en una columna.
- R3: ningún número se repite en un bloque 3×3.

Los valores deben estar entre 1 y 9, o la casilla estar vacía.

### 5.2. Unicidad de la solución

- R4: el tablero inicial debe admitir exactamente una solución completa.

Para comprobarlo basta contar soluciones hasta un máximo de dos. Si hay cero o más de una, la eliminación de pista se descarta.

### 5.3. Dificultad

La dificultad no depende solo de la cantidad de casillas vacías. Un Sudoku con pocas pistas no es necesariamente difícil. Se usan tres indicadores:

- **Técnica más avanzada requerida:** la de mayor complejidad que el solucionador necesita para completar el tablero.
- **Trabajo lógico total:** número de deducciones y puntuación acumulada de las técnicas usadas.
- **Cantidad de pistas iniciales:** criterio auxiliar para orientar la generación, nunca suficiente por sí solo.

### 5.4. Jerarquía de técnicas

| Nivel | Técnicas | Puntuación inicial |
| --- | --- | --- |
| 1 | Naked Single (1), Hidden Single (2) | 1–2 |
| 2 | Naked Pair (5), Hidden Pair (6), Pointing/Claiming (7) | 5–7 |
| 3 | Naked Triple (10), Hidden Triple (12), X-Wing (20) | 10–20 |
| 4 | Swordfish (30), XY-Wing (35), cadenas (40 o más) | 30 o más |

Las puntuaciones son parámetros iniciales y se ajustarán experimentalmente.

### 5.5. Criterios por nivel

| Nivel | Criterio lógico | Pistas orientativas |
| --- | --- | --- |
| Fácil | Se resuelve solo con Naked y Hidden Singles, sin suposiciones | 41–51 |
| Medio | Requiere al menos una técnica de nivel 2 y ninguna superior | 36–45 |
| Difícil | Requiere al menos una técnica de nivel 3 y ninguna de nivel 4 | 31–41 |
| Experto (ampliación) | Requiere al menos una técnica de nivel 4 | 27–36 |

Para la entrega, el requisito obligatorio es Fácil y Medio; Difícil se incorpora si se implementa al menos una técnica de nivel 3 (Naked Triple o X-Wing). Experto es una ampliación opcional.

### 5.6. Métrica de dificultad

Para cada tablero se calculan M (puntuación de la técnica más difícil), S (suma de puntuaciones de todas las técnicas usadas) y N (número de pasos lógicos). La puntuación es:

D(P) = 10M + S + 2N

La categoría se decide primero por la técnica más avanzada y después por D(P), que sirve para ordenar tableros dentro de un nivel.

## 6. Algoritmos

### 6.1. Resolución con backtracking y MRV

1. Buscar las casillas vacías. Si no hay ninguna, el tablero está resuelto.
2. Calcular los candidatos de cada casilla vacía (números que no violan R1–R3).
3. Elegir la casilla con menos candidatos (MRV, Minimum Remaining Values).
4. Si no tiene candidatos, retroceder: el estado es un callejón sin salida.
5. Probar cada candidato y continuar recursivamente con el tablero actualizado.

El tablero original no se modifica, ya que se usan estructuras inmutables.

### 6.2. Resolución paso a paso

Los pasos del algoritmo se representan con un tipo algebraico. Un esquema posible:

```haskell
data Paso
  = Inicio Tablero
  | Eleccion Pos [Int]        -- casilla elegida y sus candidatos
  | Intento Pos Int           -- número que se prueba
  | CallejonSinSalida Pos
  | Retroceso Pos Int         -- se deshace una decisión
  | Final Tablero

data Resultado
  = Solved Tablero
  | Unsolvable
  | MultipleSolutions Tablero Tablero
```

El solucionador devuelve la solución junto con la lista de pasos, que la interfaz muestra por consola.

### 6.3. Generación de Sudokus

1. Generar un tablero completo válido mediante backtracking con candidatos en orden aleatorio.
2. Ordenar aleatoriamente las 81 posiciones.
3. Para cada posición, eliminar temporalmente la pista.
4. Contar soluciones (límite 2). Si no hay exactamente una, restaurar la pista.
5. Evaluar la dificultad. Si el tablero sigue cumpliendo el nivel pedido, conservar la eliminación; si no, restaurarla.
6. Terminar al alcanzar el número de pistas deseado, al no quedar eliminaciones aceptables o al llegar al límite de intentos.
7. Evaluar el tablero final antes de entregarlo. Si no cumple el nivel, reintentar con un límite de intentos para evitar ciclos indefinidos.

### 6.4. Evaluación de dificultad

El evaluador es un solucionador lógico independiente del generador. Aplica las técnicas de menor a mayor nivel, registra qué técnicas usa, cuántas veces y cuántos pasos da, e identifica la técnica más avanzada. Si el tablero no se completa con las técnicas disponibles, no se acepta para el nivel solicitado.

## 7. Arquitectura

| Módulo | Responsabilidad |
| --- | --- |
| Sudoku.Types | Tipos de datos |
| Sudoku.Board | Operaciones sobre el tablero: filas, columnas, bloques |
| Sudoku.Validator | Validación de restricciones y movimientos |
| Sudoku.Solver | Backtracking, MRV, conteo de soluciones y trazas |
| Sudoku.Generator | Generación de tableros completos y eliminación de pistas |
| Sudoku.DifficultyEvaluator | Técnicas lógicas, métrica y clasificación |
| Sudoku.Service | Coordinación de operaciones |
| Main.hs | Interfaz de consola |

La lógica principal se implementa con funciones puras y estructuras inmutables. La interfaz solo usa los módulos del núcleo.

## 8. Relación con los contenidos de programación declarativa

| Contenido | Aplicación en SmartSudoku |
| --- | --- |
| Lógica y restricciones | Reglas de filas, columnas y bloques como restricciones del problema |
| Recursividad | Resolución y generación de tableros |
| Backtracking y su control | Exploración de alternativas, retroceso y poda con MRV |
| Funciones puras | Validación y transformación de tableros sin efectos laterales |
| Tipos algebraicos | Pasos del algoritmo, resultados (Solved, Unsolvable, MultipleSolutions), técnicas |
| Funciones de orden superior | Filtrado y procesamiento de candidatos (filter, map, foldr) |
| Evaluación perezosa | Exploración de soluciones bajo demanda; contar solo hasta dos con take 2 |
| Búsqueda | Exploración del espacio de soluciones |

La defensa debe explicar cómo se usa cada concepto y qué ventajas aporta.

## 9. Plan de desarrollo

| Hito | Fechas | Entrega |
| --- | --- | --- |
| 1. Representación y validación | 26–27 nov | Tablero funcional con validación |
| 2. Solucionador con backtracking | 28–29 nov | Solucionador funcional |
| 3. Resolución paso a paso | 30 nov–1 dic | Solucionador con trazas |
| 4. Generador con solución única | 2–3 dic | Generador automático funcional |
| 5. Evaluador de dificultad | 4–6 dic | Generador de niveles Fácil y Medio |
| 6. Integración | 7–8 dic | Aplicación de consola |
| 7. Pruebas y entrega | 9–10 dic | Versión final y documentación |

Orden de prioridad si hay retraso: representación y validación, solucionador, generador con solución única, paso a paso, evaluador, interfaz y, por último, técnicas avanzadas. No se añaden funcionalidades nuevas después del 8 de diciembre, salvo para corregir errores.

## 10. Pruebas y criterios de éxito

- Tableros válidos e inválidos: se detectan repeticiones en filas, columnas y bloques, y valores fuera de rango.
- Tableros sin solución: el solucionador devuelve Unsolvable.
- Solucionador: resuelve al menos tres tableros conocidos y no modifica el original.
- Generador: los tableros son distintos, válidos y de solución única, y el solucionador los resuelve.
- Evaluador: reconoce tableros fáciles e identifica cuándo hace falta una técnica de nivel 2; la dificultad no depende solo del número de pistas.
- Compilación: el proyecto compila desde cero.

## 11. Limitaciones y ampliaciones

- Las puntuaciones de las técnicas y los intervalos de D(P) requieren calibración experimental.
- Experto necesita técnicas avanzadas (Swordfish, XY-Wing, cadenas) y queda como ampliación.
- Si el evaluador no está listo, se entregará un generador de tableros válidos y únicos, indicando que la clasificación por dificultad está en desarrollo.
- Ampliaciones posibles: interfaz gráfica y modo de optimización con casillas puntuadas.

## 12. Conclusiones

SmartSudoku integra representación de restricciones, búsqueda con backtracking, generación con unicidad y evaluación lógica de la dificultad en un sistema construido con funciones puras y tipos algebraicos. El diseño modular separa generador y evaluador, lo que permite ampliar las técnicas sin reescribir el núcleo. El objetivo es entregar un sistema correcto, explicable y académicamente sólido.

## 
