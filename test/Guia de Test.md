# Guía de Pruebas - SmartSudoku

Este documento describe el propósito de cada suite de pruebas configurada en `SmartSudoku.cabal` y cómo ejecutarlas desde la terminal utilizando Cabal.

---

## 📋 Resumen de las Suites de Pruebas

| Nombre en Cabal | Archivo Principal | Tipo | Propósito Principal |
| :--- | :--- | :--- | :--- |
| **`board-validation-test`** | `BoardValidationTest.hs` | Unitario | Verifica las reglas básicas de validación del tablero: dimensiones ($9\times 9$), rangos de números ($1-9$) y detección de duplicados en filas, columnas y bloques $3\times 3$. |
| **`solver-validation-test`** | `SolverValidationTest.hs` | Validación / Rendimiento | Evalúa el motor de resolución (`solve`) con 10 tableros de distinta cantidad de celdas vacías (de 30 a 57), midiendo tiempo de CPU, validez y conservación de pistas. |
| **`solver-visual-validation`** | `SolverVisualValidation.hs` | Interactivo / Visual | Muestra paso a paso en consola cómo trabaja el algoritmo de *backtracking* y selección MRV (*Minimum Remaining Values*), permitiendo avanzar manualmente con `Enter`. |
| **`solver-logical-visual-validation`** | `SolverVisualLogicalValidation.hs` | Interactivo / Visual | Muestra paso a paso en consola cómo trabaja resolviendo el sudoku usando las 4 tecnicas implementadas, permitiendo avanzar manualmente con `Enter`. |
| **`generator-backtracking-test`** | `GeneratorBacktrackingTest.hs` | Validación | Comprueba que el generador clásico cree tableros válidos, respete el límite de casillas vacías, tenga **solución única** y rechace parámetros inválidos (ej. $< 0$ o $> 81$). |
| **`evaluator-validation`** | `EvaluatorValidationTest.hs` | Validación | Verifica que el clasificador lógico (`evaluate`) asigne correctamente la dificultad esperada (`Easy`, `Medium`, `Hard`) a un conjunto de tableros de referencia. |
| **`generator-evaluator-test`** | `GeneratorEvaluatorTest.hs` | Integración / Estadístico | Genera 20 Sudokus aleatorios (con entre 50 y 70 casillas vacías), los evalúa y muestra un resumen estadístico de la distribución de dificultades obtenidas. |
| **`intelligent-generator-test`** | `IntelligentGeneratorTest.hs` | Rendimiento / Benchmark | Evalúa el generador inteligente (búsqueda por haces / *Beam Search*) probando 3 configuraciones (*Restrictiva*, *Intermedia*, *Intensiva*) para cada dificultad, midiendo tasa de acierto y tiempos. |

---

## 🚀 Cómo Ejecutar las Pruebas

Asegúrate de estar en la raíz del proyecto (donde se encuentra el archivo `SmartSudoku.cabal`).

### 1. Ejecutar una suite específica
Utiliza el comando `cabal test` seguido del nombre de la suite definido en el archivo `.cabal`. Se recomienda añadir `--test-show-details=direct` (o `streaming`) para ver los resultados e impresiones en consola en tiempo real:

```bash
# Validación básica del tablero
cabal test board-validation-test --test-show-details=direct

# Validación del solver
cabal test solver-validation-test --test-show-details=direct

# Validación del generador con backtracking
cabal test generator-backtracking-test --test-show-details=direct

# Validación del evaluador de dificultad
cabal test evaluator-validation --test-show-details=direct

# Prueba conjunta de generador + evaluador
cabal test generator-evaluator-test --test-show-details=direct
```

### 2. Ejecutar la prueba visual interactiva
Dado que `solver-visual-validation` requiere que presiones la tecla `Enter` para avanzar paso a paso, es **obligatorio** usar `--test-show-details=direct`:

```bash
cabal test solver-visual-validation --test-show-details=direct
```

### 3. Ejecutar el benchmark del Generador Inteligente
Por defecto ejecuta 3 repeticiones por combinación (modo rápido). Si deseas ejecutar el banco completo de 10 repeticiones por combinación, pasa el argumento `--full`:

```bash
# Modo rápido (3 repeticiones por configuración/dificultad)
cabal test intelligent-generator-test --test-show-details=direct

# Modo completo (10 repeticiones por configuración/dificultad)
cabal test intelligent-generator-test --test-show-details=direct --test-option="--full"
```

### 4. Ejecutar todas las pruebas automáticas
Para correr todas las suites no interactivas a la vez:

```bash
cabal test all --test-show-details=streaming
```
*(Nota: Al ejecutar `all`, el proceso se pausará cuando llegue a `solver-visual-validation` esperando interacción por teclado).*