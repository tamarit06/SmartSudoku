# SmartSudoku

SmartSudoku es una aplicación web para generar, validar, evaluar y resolver sudokus. El proyecto combina algoritmos de búsqueda con técnicas lógicas de resolución, permitiendo trabajar con sudokus de diferentes niveles de dificultad.

Su objetivo es ofrecer una herramienta que no solo resuelva un tablero, sino que también pueda explicar el proceso lógico utilizado, comprobar la validez de las soluciones y estimar la dificultad de un sudoku según las técnicas necesarias para resolverlo.


## Funcionalidades principales

- Generación de sudokus aleatorios.
- Resolución de sudokus mediante backtracking.
- Resolución lógica mediante técnicas específicas de Sudoku.
- Evaluación y clasificación de dificultad.
- Validación de tableros y soluciones.
- Visualización del proceso de resolución lógica desde la interfaz web.
- Herramientas de prueba para comprobar el funcionamiento de los algoritmos.

## Decisiones de diseño

Estas reglas fijan qué se considera un tablero correcto y se aplican en toda la validación:

1. En el Sudoku solo pueden existir números del 1 al 9.
2. `Nothing` representa una celda vacía y no constituye un error.
3. No puede repetirse un número dentro de una fila.
4. No puede repetirse un número dentro de una columna.
5. No puede repetirse un número dentro de un bloque de 3×3.
6. Un tablero puede estar incompleto y ser válido.
7. Un tablero que se usa como problema debe tener **solución única**.

El tablero es una estructura **inmutable**: colocar un número crea un tablero nuevo y el original nunca se modifica. Esta decisión simplifica el retroceso del backtracking y hace que las funciones sean puras y fáciles de probar.


## Algoritmo de resolución: Backtracking con MRV

El solver clásico busca una solución válida para un tablero parcialmente completado. No conoce de antemano qué número va en cada casilla: prueba posibilidades, analiza sus consecuencias y retrocede cuando una decisión no puede conducir a una solución.

### Idea general

- **Backtracking:** construye la solución con decisiones provisionales y deshace la última cuando llega a un callejón sin salida.
- **MRV (*Minimum Remaining Values*):** en cada paso elige la casilla vacía con **menos candidatos**. Así se atacan primero las casillas más restringidas y los conflictos se detectan antes.

Un **candidato** es un número entre 1 y 9 que puede colocarse en una casilla sin violar las reglas (no aparece en su fila, columna ni bloque).

### Ejemplo de MRV

| Casilla | Candidatos |
|---|---|
| A | [1, 2, 5, 7] |
| B | [3, 4] |
| C | [6] |

MRV selecciona la casilla C, porque solo tiene un candidato. Si varias casillas empatan en el mínimo, puede elegirse cualquiera.

### Pasos de cada llamada recursiva

1. Si no hay casillas vacías, el tablero está completo: se devuelve como solución.
2. Se calculan los candidatos de las casillas vacías.
3. Se selecciona la casilla con menos candidatos (MRV).
4. Si esa casilla no tiene candidatos, se retrocede: la rama actual ha fracasado.
5. Para cada candidato, se crea un **nuevo tablero** con el número colocado y se resuelve recursivamente.
6. Si alguna llamada devuelve solución, se devuelve. Si todas fallan, se devuelve que no hay solución.

### El retroceso

Supongamos que se coloca el 4 en una casilla con candidatos [3, 4] y, tras varios movimientos, aparece una casilla sin candidatos. Bajo las decisiones tomadas no hay forma válida de continuar, así que el algoritmo vuelve a la última decisión con alternativas sin explorar y prueba el 3 desde el tablero que tenía antes de colocar el 4.

El retroceso no es necesariamente de un solo movimiento: puede subir varios niveles hasta encontrar una decisión que aún tenga alternativas.

### Retroceso en Haskell

Como el tablero es inmutable, no hace falta borrar manualmente los números colocados en una rama fallida. Cada llamada trabaja con su propio tablero; cuando una llamada falla, la siguiente alternativa parte del tablero anterior, que permanece intacto. El retroceso ocurre de forma natural al devolver los resultados de las llamadas recursivas.

### Casos de terminación

- **Solución encontrada:** no quedan casillas vacías y se cumplen todas las reglas.
- **Sin solución:** se probaron todos los candidatos y ninguna combinación produce un tablero completo y válido.

### Conteo de soluciones

Para garantizar la unicidad se usa el mismo mecanismo, pero **contando soluciones con límite 2**. No hace falta conocer todas las soluciones: basta con saber si hay una, ninguna o más de una. Gracias a la evaluación perezosa de Haskell, la búsqueda puede detenerse al encontrar la segunda solución.

### Resolución paso a paso

El solver puede registrar su recorrido mediante un tipo de dato algebraico de pasos
Esta traza permite mostrar las decisiones del algoritmo y sus retrocesos.

## Solver lógico

A diferencia del backtracking, este solver intenta resolver el tablero aplicando **técnicas lógicas propias del Sudoku**, como lo haría una persona. No hace suposiciones ni retrocesos.

### Técnicas implementadas

| Técnica | Puntuación | Tipo | Descripción |
|---|---:|---|---|
| Naked Single | 1 | Coloca | Una casilla vacía tiene un único candidato posible. |
| Hidden Single | 2 | Coloca | Un número solo puede ocupar una casilla dentro de una fila, columna o región. |
| Locked Candidates | 3 | Elimina | Si un número solo cabe en casillas de una unidad A y todas pertenecen también a otra unidad B, se elimina de las demás casillas de B. |
| Naked Pair | 4 | Elimina | Dos casillas de una misma unidad comparten exactamente los mismos dos candidatos: se eliminan de las demás casillas de esa unidad. |

Las puntuaciones forman una escala **relativa** de complejidad dentro del conjunto de técnicas soportadas, no una medida absoluta de la dificultad matemática de cada técnica.

### Estado del solver: tablero y candidatos

Naked Single y Hidden Single solo colocan números, pero Locked Candidates y Naked Pair **eliminan candidatos**. Esa información no se puede recalcular a partir del tablero, por lo que el solver lógico trabaja con un estado formado por:

- el tablero actual;
- los candidatos vigentes de cada casilla.

Cada paso es una **deducción**, que puede ser de dos tipos:

- `Placement técnica posición número`: coloca un número.
- `Elimination técnica [(posición, número)]`: elimina candidatos.

Al aplicar una colocación se actualiza el tablero y se elimina ese número de los candidatos de las casillas que comparten fila, columna o bloque. Al aplicar una eliminación solo se quitan los candidatos indicados. Siempre se devuelve un estado nuevo.

### Bucle de resolución

1. Se construye el estado inicial calculando los candidatos del tablero.
2. Se busca la primera deducción disponible probando las técnicas **de la más barata a la más cara**: Naked Single, Hidden Single, Locked Candidates y Naked Pair.
3. Se aplica la deducción y se vuelve a empezar desde la técnica más barata.
4. El proceso termina cuando no hay ninguna deducción aplicable. Si el tablero quedó completo, está `SolvedByLogic`; si no, queda atascado (`Stuck n`, con n casillas vacías); si aparece una casilla sin candidatos, hay una `Contradiction`.

Como cada deducción coloca un número o elimina al menos un candidato existente, el proceso **siempre termina**.

Al aplicar siempre la técnica más barata primero, la técnica más avanzada que se registra es la mínima necesaria para resolver el tablero. Esto es lo que hace fiable la clasificación.

### Cómo funciona cada técnica

**Naked Single.** Se recorren las casillas vacías. Si alguna tiene un solo candidato, ese número se coloca.

**Hidden Single.** Para cada unidad (9 filas, 9 columnas y 9 bloques) y cada número que falta en ella, se miran las casillas donde ese número aún es candidato. Si solo hay una, el número debe ir ahí aunque la casilla tenga otros candidatos.

**Locked Candidates (pointing y claiming).** Para dos unidades A y B que comparten al menos dos casillas (una línea y un bloque), si un número solo es candidato en casillas de A y todas están también en B, el número ocupará una de esas casillas, así que se elimina del resto de B. Cubre ambos sentidos:

- *Pointing:* dentro de un bloque, el número solo cabe en una fila o columna; se elimina del resto de esa fila o columna.
- *Claiming:* dentro de una fila o columna, el número solo cabe en un bloque; se elimina del resto de ese bloque.

**Naked Pair.** En una unidad se buscan dos casillas con exactamente los mismos dos candidatos, por ejemplo [3, 7] y [3, 7]. Esos dos números ocuparán esas dos casillas, así que se eliminan del resto de las casillas de la unidad.

## Evaluación de dificultad

SmartSudoku incorpora un evaluador que analiza un tablero para determinar su dificultad. La dificultad no depende de la cantidad de pistas, sino de las técnicas lógicas necesarias para resolverlo. Un Sudoku con pocas pistas no es necesariamente difícil.

El evaluador solo acepta tableros válidos y con solución única. En otro caso devuelve un error (`InvalidBoard`, `NoSolution` o `MultipleSolutions`).

### Indicadores

Para cada tablero se calculan:

- **M:** puntuación de la técnica de mayor complejidad utilizada.
- **S:** suma de las puntuaciones de todas las aplicaciones de técnicas (cada aplicación cuenta individualmente).
- **N:** número total de pasos lógicos (colocaciones y eliminaciones).

La puntuación global es:

```text
D(P) = 10M + S + 2N
```

El factor de M da más importancia a la técnica más avanzada; S y N distinguen tableros que requieren técnicas del mismo nivel pero distinto esfuerzo lógico. Si el tablero no requiere ningún paso, su puntuación es 0.

### Clasificación

La categoría se decide por la **técnica más avanzada necesaria**:

| Dificultad | Técnicas necesarias |
|---|---|
| Easy | Naked Single y Hidden Single. |
| Medium | Naked Single, Hidden Single y Locked Candidates. |
| Hard | Incluye Naked Pair, además de las técnicas anteriores. |

Si un tablero no se puede completar con las técnicas implementadas, queda fuera de estas categorías: el sistema solo clasifica en Easy, Medium y Hard.

**D(P) no determina la categoría.** Su función es ordenar y comparar tableros de una misma categoría.

Además de clasificar, el evaluador registra las técnicas empleadas y cuántas veces se aplicó cada una, y permite verificar una solución proporcionada por el usuario, comprobando que respete las restricciones y corresponda a una solución válida.

## Generación de sudokus

### Generador aleatorio (genérico)

El generador genérico usa backtracking y funciona en dos fases:

1. **Tablero completo.** Se genera una solución completa válida con backtracking, probando los candidatos en orden aleatorio, de modo que cada ejecución produce un tablero distinto.
2. **Eliminación de pistas.** Se recorren las casillas en orden aleatorio. Para cada una se quita temporalmente el número y se cuentan las soluciones (límite 2):
   - Si el tablero tiene exactamente una solución, la eliminación se conserva.
   - Si tiene cero o más de una, se restaura la pista.

El resultado es un tablero con solución única, y se conserva la solución de la que se partió. Este generador no controla la dificultad: produce un Sudoku y no sabe si es fácil o difícil.

### Generador inteligente por niveles de dificultad

El generador inteligente **no genera un tablero desde cero a ciegas**. Su punto de partida es un Sudoku producido por el generador genérico: lo evalúa, determina qué nivel tiene y, según esté por debajo o por encima del nivel pedido, lo modifica para subirlo o bajarlo hasta que coincida.

La función principal `generateIntelligentSudoku` recibe una dificultad objetivo (`Easy`, `Medium` o `Hard`) y una configuración de búsqueda (`SearchConfig`: `beamWidth`, `maxDepth`, `maxEvaluations`, `maxRestarts`, `maxMoves`). Devuelve un `GenerationResult`:

- `ExactDifficulty tablero evaluación`: el tablero cumple exactamente el nivel pedido.
- `BestAvailable tablero evaluación`: no se halló el nivel exacto y se devuelve el mejor candidato visto.
- `NoCandidateFound`: no se obtuvo ningún tablero utilizable.

#### Etapa 1: tablero inicial

En cada intento se obtiene un tablero con solución única del generador genérico. El número de casillas que se intenta eliminar depende del nivel pedido (Easy 45, Medium 53, Hard 56). Si el tablero no es evaluable, el intento se descarta y se reinicia.

#### Etapa 2: evaluación

Se evalúa el tablero con el evaluador de dificultad. Si ya cumple el perfil del nivel pedido, se devuelve inmediatamente como `ExactDifficulty`.

#### Etapa 3: perfil y objetivo de la búsqueda

Cada nivel tiene un perfil con dos condiciones:

- **Técnicas permitidas:** las del nivel y las inferiores.
- **Técnicas requeridas:** al menos una propia del nivel (Locked Candidates para Medium, Naked Pair para Hard).

Un tablero que se atasca o necesita técnicas no permitidas es **demasiado difícil**. De ahí sale el objetivo, que se recalcula en cada nodo:

- Si el tablero es demasiado difícil: `DecreaseDifficulty`, es decir, **restaurar pistas**.
- Si no lo es y aún no alcanza el nivel: `IncreaseDifficulty`, es decir, **quitar pistas**.

#### Etapa 4: búsqueda en haz (beam search)

Si el tablero inicial no cumple el perfil, empieza una búsqueda en haz.

**Movimientos.** Cada cambio es una eliminación o restauración de pista (`ClueRemoved` / `ClueRestored`, con posición y número). Se generan a partir del análisis de oportunidades:

- **Oportunidades reales:** pasos lógicos que ya se pueden aplicar.
- **Potenciales estructurales:** patrones incompletos de Naked Pair o Locked Candidates que un cambio podría completar (quitando pistas) o destruir (restaurándolas).

Si no hay movimientos dirigidos, se usan movimientos exploratorios. Las restauraciones usan siempre el valor de la solución original, de modo que las pistas del tablero siempre pertenecen a esa solución.

**Evaluación de cada hijo.** Cada tablero hijo se evalúa. Si deja de tener solución única, se descarta sin gastar presupuesto. Si cumple el perfil, la búsqueda termina con `ExactDifficulty`. En otro caso se calcula su ranking.

**Ranking.** Hay dos casos:

- `TooHard`: demasiado difícil; solo se conserva si se está bajando la dificultad.
- `OnTrack`: candidato válido, ordenado por presión de dificultad, proximidad a una técnica requerida, número de potenciales estructurales, progreso lógico, puntuación y casillas vacías.

La **presión de dificultad** responde a que muchos tableros fáciles se resuelven solo con Singles aunque tengan pocas pistas. Se calcula sumando, para cada técnica permitida, las casillas que quedan vacías al resolver el tablero usando solo técnicas hasta ese límite. Un tablero que depende más de técnicas avanzadas tiene más presión, lo que da una pendiente que seguir hacia el nivel siguiente. Cualquier `OnTrack` es mejor que cualquier `TooHard`.

**Haz.** De todos los hijos se conservan los `beamWidth` mejores, que forman la frontera del siguiente nivel de búsqueda.

**Parada.** Se encontró un tablero exacto, se llegó a `maxDepth`, se agotaron las `maxEvaluations` o la frontera quedó vacía.

#### Etapa 5: reinicios

Si no se encuentra el nivel exacto, se parte de un tablero inicial nuevo, hasta `maxRestarts` veces. Entre intentos se conserva el mejor resultado por ranking. Al agotar los reinicios se devuelve ese mejor resultado, o `NoCandidateFound` si nunca hubo ninguno.

#### Pseudocódigo

```text
generar(nivel, config):
  repetir hasta maxRestarts + 1 veces:
    tablero ← generadorGenerico()            // con solución única
    evaluación ← evaluar(tablero)
    si cumple(perfil(nivel), evaluación): devolver Exact
    frontera ← [tablero]
    mientras haya frontera, profundidad < maxDepth, evaluaciones < maxEvaluations:
      para cada padre en frontera:
        objetivo ← subir o bajar según evaluar(padre)
        para cada movimiento válido (máx. maxMoves):
          hijo ← aplicar(movimiento, padre)
          si evaluar(hijo) falla: continuar  // dejó de ser único
          si cumple(perfil(nivel), hijo): devolver Exact
          guardar (hijo, ranking(hijo))
      frontera ← mejores beamWidth hijos
    recordar el mejor candidato del intento
  devolver el mejor candidato como BestAvailable
```

#### Garantías y límites

- Todo tablero devuelto es válido, tiene solución única y sus pistas pertenecen a la solución de partida.
- `ExactDifficulty` garantiza el nivel pedido, comprobado por el evaluador. `BestAvailable` no lo garantiza y su nivel real puede ser distinto.
- El coste lo controla la configuración, porque cada evaluación implica contar soluciones y resolver lógicamente.
- Con solo cuatro técnicas implementadas, el nivel Hard exige que Naked Pair resulte necesario, por lo que es el más difícil de obtener.
- Mientras el generador inteligente siga en desarrollo, puede devolver `BestAvailable` con frecuencia.


## Interfaz web

La aplicación cuenta con una interfaz web que permite interactuar con las funcionalidades del proyecto.

Desde ella se puede:

- Generar un Sudoku aleatorio.
- Visualizar el tablero generado.
- Consultar su dificultad.
- Resolver el tablero mediante técnicas lógicas.
- Visualizar los pasos y técnicas aplicadas durante la resolución.

El frontend se comunica con el backend mediante una API HTTP. La interfaz web utiliza el solver lógico para mostrar el proceso de resolución y las técnicas aplicadas.

## Pruebas y herramientas de testing

El proyecto incluye una carpeta `tester` con herramientas para comprobar los distintos componentes del sistema.

Se contemplan pruebas para:

1. **Validación de tableros:** comprobar que las funciones de validación detecten correctamente tableros válidos e inválidos, incluidos casos límite.
2. **Movimientos:** comprobar que colocar un número respeta las reglas y que el tablero original no se modifica.
3. **Generador genérico:** generar varios sudokus y comprobar que son distintos, válidos y de solución única.
4. **Solver mediante backtracking:** verificar que encuentre soluciones correctas y gestione los casos sin solución.
5. **Visualización del solver:** observar y comprobar los pasos del proceso de resolución.
6. **Evaluador y solver lógico:** probar cada técnica con tableros de solución conocida, comprobar que las deducciones sean correctas, la clasificación de dificultad y la validación de tableros y soluciones.
7. **Generador de sudokus por niveles:** comprobar el generador inteligente que continúa en desarrollo.

Estas herramientas permiten evaluar los algoritmos de manera independiente y detectar posibles errores antes de integrarlos en la aplicación.

## Tecnologías utilizadas

- **Haskell:** implementación de la lógica, algoritmos de generación, resolución y evaluación.
- **GHC 9.10.3 y Cabal:** compilación y gestión del proyecto.
- **GHCi:** entorno interactivo para probar funciones.
- **Scotty:** desarrollo de la API HTTP del backend.
- **HTML:** estructura de la interfaz web.
- **CSS:** estilos y diseño visual.
- **JavaScript:** interacción con la interfaz y comunicación con el backend.
- **Python 3:** servidor local para ejecutar el frontend durante el desarrollo.

## Requisitos previos

Antes de ejecutar el proyecto, es necesario tener instalados:

- GHC (Glasgow Haskell Compiler).
- Cabal.
- Python 3.
- Git.

Se recomienda utilizar GHC 9.10.3 o una versión compatible con las dependencias del proyecto.

### Comprobar las instalaciones

```bash
ghc --version
cabal --version
python3 --version
git --version
```

## Instalación y ejecución

### 1. Clonar el repositorio

```bash
git clone <URL_DEL_REPOSITORIO>
cd SmartSudoku
```

### 2. Preparar el backend

Actualizar los índices de paquetes de Cabal:

```bash
cabal update
```

Construir el proyecto:

```bash
cabal build
```

### 3. Ejecutar el backend

Desde la raíz del proyecto:

```bash
cabal run SmartSudoku
```

El backend iniciará el servidor HTTP y expondrá los endpoints de la API.

### 4. Ejecutar el frontend

Abrir una segunda terminal y acceder al directorio donde se encuentra el frontend.

Por ejemplo, si los archivos web están en una carpeta `frontend`:

```bash
cd frontend
```

Iniciar el servidor local de Python:

```bash
python3 -m http.server 5500
```

Abrir en el navegador:

```text
http://localhost:5500
```

**Importante:** el backend y el frontend deben permanecer ejecutándose en terminales independientes para que la aplicación pueda comunicarse correctamente.

## Relación con la programación declarativa

| Concepto | Aplicación en SmartSudoku |
|---|---|
| Lógica y restricciones | Las reglas de filas, columnas y bloques son las restricciones del problema. |
| Recursividad | Resolución con backtracking, búsqueda del generador y ciclo de reintentos. |
| Backtracking | Exploración de alternativas y retroceso, con poda mediante MRV. |
| Funciones puras | Validación, resolución, evaluación y búsqueda no tienen efectos laterales. Solo la generación aleatoria vive en `IO`. |
| Estructuras inmutables | El tablero y el estado nunca se modifican: cada paso crea uno nuevo. |
| Tipos algebraicos | Deducciones (`Placement`, `Elimination`), resultados (`GenerationResult`, `LogicOutcome`), pasos del solver y ranking de candidatos. |
| Funciones de orden superior | `filter`, `map`, `sortBy`, `take` y listas por comprensión para candidatos, buscadores y movimientos. |
| Evaluación perezosa | El conteo de soluciones puede detenerse al encontrar la segunda. |
| Orden derivado de los tipos | El orden del ranking de candidatos sale de `deriving Ord` por constructores y campos. |

## Declaración de uso de inteligencia artificial

Se declara el uso de herramientas de inteligencia artificial generativa, como ChatGPT y Claude, como apoyo durante el desarrollo del proyecto.
- Planificación: se utilizó IA como apoyo para elaborar el plan de desarrollo por hitos. Las propuestas generadas fueron revisadas y adaptadas por el autor.
- Apoyo en la implementación: se empleó IA para consultar conceptos de programación en Haskell, analizar posibles soluciones y recibir orientación durante la implementación de algunos módulos. El código resultante fue revisado, adaptado e integrado por el autor.
- Pruebas y depuración: se utilizó IA para proponer casos de prueba, analizar errores de compilación y ejecución, y apoyar la revisión del comportamiento de los algoritmos.
- Documentación: se empleó IA como apoyo en la organización, redacción y revisión de la documentación técnica del proyecto.
Las herramientas de IA se utilizaron como recursos de asistencia, no como sustitutos del trabajo de desarrollo ni del criterio del autor. Las decisiones de diseño, la revisión del código y la validación de los resultados son responsabilidad del autor, quien comprende y asume la responsabilidad sobre el contenido final del proyecto.

## Estado actual y trabajo futuro

SmartSudoku cuenta con una base funcional que integra generación aleatoria, resolución mediante backtracking, resolución lógica, evaluación de dificultad y una interfaz web.

El generador inteligente orientado a producir sudokus de niveles específicos continúa en desarrollo. Su objetivo es integrar la generación y la evaluación para obtener tableros que correspondan realmente a la dificultad solicitada.

Líneas de trabajo futuro:

- Calibrar experimentalmente las puntuaciones y los intervalos de D(P).
- Implementar más técnicas de resolución  y valorar un nivel superior (Expert) para los tableros que las necesiten.
- Mejorar la tasa de éxito del generador inteligente (`ExactDifficulty`).

**SmartSudoku — Generación, evaluación y resolución inteligente de sudokus.**
