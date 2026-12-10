# SmartSudoku

SmartSudoku es una aplicación web para generar, validar, evaluar y resolver sudokus. El proyecto combina algoritmos de búsqueda con técnicas lógicas de resolución, permitiendo trabajar con sudokus de diferentes niveles de dificultad.

Su objetivo es ofrecer una herramienta que no solo resuelva un tablero, sino que también pueda explicar el proceso lógico utilizado, comprobar la validez de las soluciones y estimar la dificultad de un sudoku según las técnicas necesarias para resolverlo.


![Interfaz principal de SmartSudoku](Docs/img/VistaPrincipal.png)

## Funcionalidades principales

- Generación de sudokus aleatorios.
- Resolución de sudokus mediante backtracking.
- Resolución lógica mediante técnicas específicas de Sudoku.
- Evaluación y clasificación de dificultad.
- Validación de tableros y soluciones.
- Visualización del proceso de resolución lógica desde la interfaz web.
- Herramientas de prueba para comprobar el funcionamiento de los algoritmos.

## Algoritmos de resolución

El proyecto implementa dos enfoques diferentes para resolver sudokus.

### 1. Solver mediante Backtracking con MRV

Este algoritmo utiliza búsqueda con retroceso (*Backtracking*) y la heurística MRV (*Minimum Remaining Values*) para resolver sudokus.

MRV establece que, en cada paso, se debe seleccionar primero la casilla vacía que tenga la menor cantidad de candidatos posibles. De esta manera, el algoritmo prioriza las casillas más restringidas y puede detectar antes las situaciones en las que no existe una solución válida.

Su funcionamiento general es:

1. Identifica las casillas vacías del tablero.
2. Calcula los candidatos válidos para cada casilla.
3. Selecciona mediante MRV la casilla que tenga el menor número de candidatos.
4. Intenta colocar uno de los valores posibles.
5. Continúa recursivamente con el siguiente estado del tablero.
6. Si llega a una contradicción, retrocede (*backtracking*) y prueba otra alternativa.
7. Repite el proceso hasta encontrar una solución o determinar que el tablero no tiene solución.

La combinación de Backtracking y MRV permite explorar las posibilidades de manera más eficiente que una búsqueda que seleccione las casillas sin considerar la cantidad de candidatos.

Este algoritmo también se utiliza como base para la generación de sudokus aleatorios.

### 2. Solver lógico

A diferencia del backtracking, este solver intenta resolver el tablero aplicando técnicas lógicas propias del Sudoku.

Se implementaron cuatro técnicas:

| Técnica | Descripción |
|---|---|
| Naked Single | Una casilla tiene un único candidato posible. |
| Hidden Single | Un número solo puede ocupar una casilla dentro de una fila, columna o región. |
| Naked Pair | Dos casillas de una misma unidad comparten exactamente los mismos dos candidatos, permitiendo eliminarlos de las demás casillas de esa unidad. |
| Locked Candidate | Permite eliminar candidatos cuando su posición está restringida a una misma fila o columna dentro de una región. |

El solver aplica estas técnicas para avanzar en la resolución sin recurrir directamente a la búsqueda por prueba y error.

La interfaz web utiliza este solver lógico para mostrar el proceso de resolución y las técnicas aplicadas.

## Evaluación de dificultad

SmartSudoku incorpora un evaluador que analiza un tablero para determinar su dificultad.

El evaluador utiliza las técnicas lógicas implementadas y considera cuáles son necesarias para resolver el Sudoku.

La clasificación contempla los siguientes niveles:

| Dificultad | Técnicas necesarias |
|---|---|
| Easy | Naked Single y Hidden Single. |
| Medium | Naked Single, Hidden Single y Locked Candidate. |
| Hard | Incluye Naked Pair, además de las técnicas anteriores. |

Además de clasificar la dificultad, el evaluador comprueba la validez del tablero y analiza si existe una solución única.

También permite verificar una solución proporcionada por el usuario, comprobando que respete las restricciones del Sudoku y corresponda a una solución válida.

## Generación de sudokus

Actualmente, el proyecto cuenta con un generador aleatorio que utiliza backtracking.

Este generador parte de un tablero resuelto y elimina determinados números para obtener un nuevo Sudoku. El proceso conserva la solución correspondiente al tablero generado.

Se encuentra en desarrollo un generador inteligente por niveles de dificultad. La idea es generar sudokus que cumplan con una dificultad objetivo, utilizando el evaluador para comprobar y ajustar los tableros generados.

## Interfaz web

La aplicación cuenta con una interfaz web que permite interactuar con las funcionalidades del proyecto.

Desde ella se puede:

- Generar un Sudoku aleatorio.
- Visualizar el tablero generado.
- Consultar su dificultad.
- Resolver el tablero mediante técnicas lógicas.
- Visualizar los pasos y técnicas aplicadas durante la resolución.

El frontend se comunica con el backend mediante una API HTTP.

## Pruebas y herramientas de testing

El proyecto incluye una carpeta `tester` con herramientas para comprobar los distintos componentes del sistema.

Se contemplan pruebas para:

1. **Validación de tableros:** comprobar que las funciones de validación detecten correctamente tableros válidos e inválidos.
2. **Generador genérico:** comprobar el funcionamiento del generador de sudokus.
3. **Solver mediante backtracking:** verificar que encuentre soluciones correctas y gestione los casos sin solución.
4. **Visualización del solver:** observar y comprobar los pasos del proceso de resolución.
5. **Evaluador:** probar la clasificación de dificultad y la validación de tableros y soluciones.
6. **Generador de sudokus por niveles:** comprobar el generador inteligente que continúa en desarrollo.

Estas herramientas permiten evaluar los algoritmos de manera independiente y detectar posibles errores antes de integrarlos en la aplicación.

## Tecnologías utilizadas

- **Haskell:** implementación de la lógica, algoritmos de generación, resolución y evaluación.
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

## Estado actual del proyecto

SmartSudoku cuenta con una base funcional que integra generación aleatoria, resolución mediante backtracking, resolución lógica, evaluación de dificultad y una interfaz web.

El generador inteligente orientado a producir sudokus de niveles específicos continúa en desarrollo. Su objetivo es integrar la generación y la evaluación para obtener tableros que correspondan realmente a la dificultad solicitada.

**SmartSudoku — Generación, evaluación y resolución inteligente de sudokus.**
