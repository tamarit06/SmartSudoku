
// ==========================================
// CONFIGURACION
// ==========================================

const API_BASE_URL = "http://localhost:3000/api/sudoku";

const RANDOM_ENDPOINT = `${API_BASE_URL}/generate/random`;
const LOGICAL_SOLVER_ENDPOINT = `${API_BASE_URL}/solve/logically`;

const AUTOPLAY_DELAY = 900;


// ==========================================
// ELEMENTOS DEL DOM
// ==========================================

const boardElement = document.getElementById("sudoku-board");

const generateButton = document.getElementById("generate-button");
const solveButton = document.getElementById("solve-button");
const nextStepButton = document.getElementById("next-step-button");
const autoplayButton = document.getElementById("autoplay-button");
const stopButton = document.getElementById("stop-button");
const resetButton = document.getElementById("reset-button");

const difficultyLabel = document.getElementById("difficulty-label");
const currentDifficulty = document.getElementById("current-difficulty");

const progressElement = document.getElementById("progress");
const messageElement = document.getElementById("game-message");

const stepCard = document.getElementById("step-card");
const stepCounter = document.getElementById("step-counter");
const totalStepsElement = document.getElementById("total-steps");
const solverResult = document.getElementById("solver-result");

const numberButtons = document.querySelectorAll(".number-pad button");


// ==========================================
// ESTADO DEL JUEGO
// ==========================================

let originalBoard = null;
let currentBoard = null;
let solutionBoard = null;

let selectedCell = null;
let resultModalOpen = false;

// Resultado del solver lógico.

let logicalSteps = [];
let currentStepIndex = 0;

// Control de reproducción automática.

let autoplayInterval = null;


// ==========================================
// 1. CREAR TABLERO
// ==========================================

function createBoard() {

    boardElement.innerHTML = "";

    for (let row = 0; row < 9; row++) {

        for (let column = 0; column < 9; column++) {

            const cell = document.createElement("button");

            cell.type = "button";
            cell.classList.add("cell");

            cell.dataset.row = row;
            cell.dataset.column = column;

            cell.setAttribute(
                "aria-label",
                `Fila ${row + 1}, columna ${column + 1}`
            );

            cell.addEventListener("click", () => {
                selectCell(row, column);
            });

            boardElement.appendChild(cell);
        }
    }
}


// ==========================================
// 2. SELECCIONAR CELDA
// ==========================================

function selectCell(row, column) {

    if (!currentBoard) {
        return;
    }

    if (originalBoard[row][column] !== null) {
        return;
    }

    selectedCell = { row, column };

    renderBoard();
}


// ==========================================
// 3. MOSTRAR TABLERO
// ==========================================

function renderBoard() {

    if (!currentBoard) {
        return;
    }

    const cells = boardElement.querySelectorAll(".cell");

    cells.forEach((cell, index) => {

        const row = Math.floor(index / 9);
        const column = index % 9;

        const value = currentBoard[row][column];

        const isOriginal =
            originalBoard[row][column] !== null;

        cell.textContent = value ?? "";

        cell.classList.toggle("given", isOriginal);

        cell.classList.toggle(
            "user-entry",
            !isOriginal &&
            value !== null &&
            !cell.classList.contains("solver-entry")
        );

        cell.classList.toggle(
            "selected",
            selectedCell?.row === row &&
            selectedCell?.column === column
        );

        // Comprobar si el numero introducido coincide
        // con la solucion unica del Sudoku.

        const isIncorrect =
            !isOriginal &&
            value !== null &&
            solutionBoard !== null &&
            value !== solutionBoard[row][column];

        cell.classList.toggle("conflict", isIncorrect);
    });

    updateProgress();
}


// ==========================================
// 4. VALIDAR TABLERO
// ==========================================

function validateBoard(board) {

    const valid =
        Array.isArray(board) &&
        board.length === 9 &&
        board.every(row =>
            Array.isArray(row) &&
            row.length === 9 &&
            row.every(value =>
                value === null ||
                (
                    Number.isInteger(value) &&
                    value >= 1 &&
                    value <= 9
                )
            )
        );

    if (!valid) {
        throw new Error("The API returned an invalid Sudoku board");
    }
}


// ==========================================
// 5. LEER RESPUESTA HTTP
// ==========================================

async function readResponse(response) {

    const responseText = await response.text();

    let data;

    try {
        data = JSON.parse(responseText);
    } catch {
        throw new Error(
            responseText || "The server returned an invalid response"
        );
    }

    if (!response.ok) {

        throw new Error(
            data.error ||
            data.message ||
            `HTTP error: ${response.status}`
        );
    }

    return data;
}


// ==========================================
// 6. GENERAR SUDOKU ALEATORIO
// ==========================================

async function generateSudoku() {

    stopAutoplay();

    generateButton.disabled = true;
    generateButton.textContent = "Generating...";

    showMessage("Generating random Sudoku...", "info");

    try {

        const response = await fetch(RANDOM_ENDPOINT, {
            method: "POST"
        });

        const data = await readResponse(response);

        console.log("Random Sudoku response:", data);

        validateBoard(data.board);
        validateBoard(data.solution);

        // Guardar el tablero, su estado inicial
        // y su solucion unica.

        originalBoard = data.board.map(row => [...row]);

        currentBoard = data.board.map(row => [...row]);

        solutionBoard = data.solution.map(row => [...row]);

        closeResultModal();

        selectedCell = null;

        // Reiniciar el estado del solver.

        resetSolverState();

        // Actualizar interfaz.

        difficultyLabel.textContent = "Random";
        currentDifficulty.textContent = "Random";

        renderBoard();

        showMessage(
            "Random Sudoku generated successfully!",
            "success"
        );

    } catch (error) {

        console.error("Generation error:", error);

        showMessage(
            `Error: ${error.message}`,
            "error"
        );

    } finally {

        generateButton.disabled = false;

        generateButton.textContent =
            "Generate random Sudoku →";
    }
}


// ==========================================
// 7. REINICIAR ESTADO DEL SOLVER
// ==========================================

function resetSolverState() {

    stopAutoplay();

    logicalSteps = [];
    currentStepIndex = 0;

    nextStepButton.disabled = true;
    autoplayButton.disabled = true;
    stopButton.disabled = true;

    solveButton.disabled = false;

    stepCounter.textContent = "0 / 0";

    totalStepsElement.textContent = "0";

    solverResult.textContent = "—";

    stepCard.innerHTML = `
        <p class="step-placeholder">
            Press "Solve logically" to see how
            the algorithm solves the Sudoku.
        </p>
    `;

    // Eliminar las marcas visuales de pasos anteriores.

    boardElement
        .querySelectorAll(".cell")
        .forEach(cell => {
            cell.classList.remove("solver-entry");
        });
}


// ==========================================
// 8. SOLICITAR RESOLUCION LOGICA
// ==========================================

async function solveSudokuLogically() {

    if (!originalBoard) {

        showMessage(
            "Generate a Sudoku first.",
            "error"
        );

        return;
    }

    stopAutoplay();

    solveButton.disabled = true;

    solveButton.textContent = "Analyzing Sudoku...";

    showMessage(
        "The logical solver is analyzing the board...",
        "info"
    );

    try {

        const response = await fetch(LOGICAL_SOLVER_ENDPOINT, {

            method: "POST",

            headers: {
                "Content-Type": "application/json"
            },

            body: JSON.stringify({

                // Enviar el tablero original.

                board: originalBoard.map(row => [...row])

            })
        });

        const data = await readResponse(response);

        console.log("Logical solver response:", data);

        validateBoard(data.finalBoard);

        if (!Array.isArray(data.steps)) {
            throw new Error("The solver returned an invalid steps list");
        }

        // Guardar los pasos devueltos por el backend.

        logicalSteps = data.steps;

        currentStepIndex = 0;

        // Volver al tablero original para reproducir los pasos.

        currentBoard = originalBoard.map(row => [...row]);

        selectedCell = null;

        clearSolverHighlights();

        renderBoard();

        // Información general.

        totalStepsElement.textContent = logicalSteps.length;

        stepCounter.textContent =
            `0 / ${logicalSteps.length}`;

        solverResult.textContent = data.outcome;

        // Activar controles.

        nextStepButton.disabled = logicalSteps.length === 0;
        autoplayButton.disabled = logicalSteps.length === 0;

        if (data.outcome === "solved") {

            showMessage(
                `The solver found a logical solution using ${logicalSteps.length} steps.`,
                "success"
            );

        } else if (data.outcome === "stuck") {

            showMessage(
                "The solver got stuck. Some cells require techniques that are not implemented.",
                "info"
            );

        } else {

            showMessage(
                "The solver detected a contradiction in the board.",
                "error"
            );
        }

        // Mostrar el primer paso sin aplicarlo todavía.

        if (logicalSteps.length > 0) {

            showStepPreview(logicalSteps[0], 1);

        } else {

            showFinalResult(data.outcome, data.remainingCells);
        }

    } catch (error) {

        console.error("Logical solver error:", error);

        showMessage(
            `Error: ${error.message}`,
            "error"
        );

    } finally {

        solveButton.disabled = false;

        solveButton.textContent = "Solve logically";
    }
}


// ==========================================
// 9. MOSTRAR INFORMACION DE UN PASO
// ==========================================

function showStepPreview(step, number) {

    const technique = formatTechnique(step.technique);

    const region = formatRegion(step.region);

    const effect = step.effect;

    let description = "";

    if (effect.type === "placement") {

        description =
            `The solver places ${effect.value} in row ${effect.row + 1}, column ${effect.column + 1}.`;

    } else if (effect.type === "elimination") {

        const eliminations = effect.eliminations || [];

        description =
            `The solver eliminates ${eliminations.length} candidate(s). ` +
            eliminations.map(item =>
                `${item.value} from row ${item.row + 1}, column ${item.column + 1}`
            ).join("; ") + ".";
    }

    stepCard.innerHTML = `
        <p class="step-number">
            STEP ${number}
        </p>

        <h4 class="step-title">
            ${technique}
        </h4>

        <p class="step-description">
            ${description}
        </p>

        <span class="step-technique">
            ${technique}
        </span>

        <p class="step-region">
            Region: ${region}
        </p>
    `;
}


// ==========================================
// 10. APLICAR UN PASO
// ==========================================

function applyLogicalStep(step) {

    const effect = step.effect;

    if (effect.type === "placement") {

        const row = effect.row;
        const column = effect.column;

        currentBoard[row][column] = effect.value;

        // Marcar visualmente la celda modificada.

        const cellIndex = row * 9 + column;

        const cell = boardElement.children[cellIndex];

        cell.classList.add("solver-entry");

        cell.classList.remove("user-entry");

    }

    // Las eliminaciones no cambian el tablero visible,
    // porque todavía no mostramos candidatos en las celdas.

    renderBoard();
}


// ==========================================
// 11. AVANZAR AL SIGUIENTE PASO
// ==========================================

function nextLogicalStep() {

    if (currentStepIndex >= logicalSteps.length) {
        finishPlayback();
        return;
    }

    const step = logicalSteps[currentStepIndex];

    // Aplicar el paso al tablero.

    applyLogicalStep(step);

    // Actualizar la explicación.

    showStepPreview(
        step,
        currentStepIndex + 1
    );

    currentStepIndex++;

    stepCounter.textContent =
        `${currentStepIndex} / ${logicalSteps.length}`;

    // Comprobar si hemos terminado.

    if (currentStepIndex >= logicalSteps.length) {

        finishPlayback();

    } else {

        nextStepButton.disabled = false;
    }
}


// ==========================================
// 12. REPRODUCCION AUTOMATICA
// ==========================================

function startAutoplay() {

    if (
        logicalSteps.length === 0 ||
        currentStepIndex >= logicalSteps.length
    ) {
        return;
    }

    autoplayButton.disabled = true;
    nextStepButton.disabled = true;
    stopButton.disabled = false;

    showMessage(
        "Playing logical solving steps...",
        "info"
    );

    autoplayInterval = setInterval(() => {

        nextLogicalStep();

        if (currentStepIndex >= logicalSteps.length) {
            stopAutoplay();
        }

    }, AUTOPLAY_DELAY);
}


// ==========================================
// 13. DETENER REPRODUCCION
// ==========================================

function stopAutoplay() {

    if (autoplayInterval !== null) {

        clearInterval(autoplayInterval);

        autoplayInterval = null;
    }

    stopButton.disabled = true;

    if (currentStepIndex < logicalSteps.length) {

        autoplayButton.disabled = false;
        nextStepButton.disabled = false;
    }
}


// ==========================================
// 14. FINALIZAR REPRODUCCION
// ==========================================

function finishPlayback() {

    stopAutoplay();

    nextStepButton.disabled = true;
    autoplayButton.disabled = true;

    const result = solverResult.textContent;

    if (result === "solved") {

        stepCard.innerHTML = `
            <p class="step-number solver-complete">
                SOLUTION COMPLETED
            </p>

            <h4 class="step-title">
                Sudoku solved!
            </h4>

            <p class="step-description">
                The logical solver completed the board
                using the available techniques.
            </p>
        `;

        showMessage(
            "Sudoku solved successfully!",
            "success"
        );

    } else if (result === "stuck") {

        showFinalResult("stuck", null);

    } else {

        showFinalResult("contradiction", null);
    }
}


// ==========================================
// 15. MOSTRAR RESULTADO FINAL
// ==========================================

function showFinalResult(outcome, remainingCells) {

    let title;
    let description;
    let resultClass;

    if (outcome === "solved") {

        title = "Sudoku solved!";
        description = "The board was completely solved.";
        resultClass = "solver-complete";

    } else if (outcome === "stuck") {

        title = "Solver got stuck";
        description =
            "The implemented logical techniques were not enough to complete this Sudoku.";

        if (remainingCells !== null) {
            description += ` Remaining cells: ${remainingCells}.`;
        }

        resultClass = "solver-stuck";

    } else {

        title = "Contradiction detected";
        description =
            "The solver found an inconsistency in the board.";

        resultClass = "solver-stuck";
    }

    stepCard.innerHTML = `
        <p class="step-number ${resultClass}">
            SOLVER RESULT
        </p>

        <h4 class="step-title">
            ${title}
        </h4>

        <p class="step-description">
            ${description}
        </p>
    `;
}


// ==========================================
// 16. FORMATEAR TECNICAS
// ==========================================

function formatTechnique(technique) {

    const names = {

        NakedSingle: "Naked Single",

        HiddenSingle: "Hidden Single",

        LockedCandidates: "Locked Candidates",

        NakedPair: "Naked Pair"

    };

    return names[technique] || technique;
}


// ==========================================
// 17. FORMATEAR REGIONES
// ==========================================

function formatRegion(region) {

    if (!region) {
        return "No specific region";
    }

    const index = region.index + 1;

    switch (region.type) {

        case "row":
            return `Row ${index}`;

        case "column":
            return `Column ${index}`;

        case "block":
            return `Block ${index}`;

        default:
            return "Unknown region";
    }
}


// ==========================================
// 18. LIMPIAR MARCAS DEL SOLVER
// ==========================================

function clearSolverHighlights() {

    boardElement
        .querySelectorAll(".cell")
        .forEach(cell => {

            cell.classList.remove("solver-entry");

            cell.classList.remove("user-entry");

        });
}


// ==========================================
// 19. INTRODUCIR NUMEROS MANUALMENTE
// ==========================================

function enterNumber(number) {

    if (!currentBoard || !selectedCell) {
        return;
    }

    // Si se modifica el tablero, invalidamos
    // la demostración anterior.

    resetSolverState();

    const { row, column } = selectedCell;

    if (originalBoard[row][column] !== null) {
        return;
    }

    closeResultModal();

    currentBoard[row][column] = number;

    renderBoard();
    validatePlayerProgress();
}


// ==========================================
// 20. BORRAR NUMERO
// ==========================================

function eraseNumber() {

    if (!currentBoard || !selectedCell) {
        return;
    }

    resetSolverState();

    const { row, column } = selectedCell;

    if (originalBoard[row][column] !== null) {
        return;
    }

    currentBoard[row][column] = null;

    closeResultModal();
    renderBoard();
    validatePlayerProgress();
}


// ==========================================
// 21. VALIDAR PROGRESO DEL JUGADOR
// ==========================================

function validatePlayerProgress() {

    if (!currentBoard || !solutionBoard) {
        return;
    }

    const isComplete = currentBoard.every(row =>
        row.every(value => value !== null)
    );

    if (!isComplete) {
        closeResultModal();
        return;
    }

    const isSolved = currentBoard.every((row, rowIndex) =>
        row.every((value, columnIndex) =>
            value === solutionBoard[rowIndex][columnIndex]
        )
    );

    showResultModal(isSolved);
}


// ==========================================
// 22. MODAL DE RESULTADO
// ==========================================

function showResultModal(isSolved) {

    if (resultModalOpen) {
        return;
    }

    closeResultModal();

    const overlay = document.createElement("div");
    overlay.id = "result-overlay";
    overlay.className = "result-overlay";

    overlay.innerHTML = `
        <section class="result-modal" role="dialog" aria-modal="true"
                 aria-labelledby="result-modal-title">
            <div class="result-icon ${isSolved ? "success" : "error"}">
                ${isSolved ? "✓" : "!"}
            </div>

            <h2 id="result-modal-title">
                ${isSolved ? "Congratulations!" : "Not quite!"}
            </h2>

            <p>
                ${
                    isSolved
                        ? "You solved the Sudoku correctly. Excellent work!"
                        : "The board is complete, but some numbers are incorrect. Check the red cells."
                }
            </p>

            <button type="button" id="close-result-button">
                Continue
            </button>
        </section>
    `;

    document.body.appendChild(overlay);
    resultModalOpen = true;

    document
        .getElementById("close-result-button")
        .addEventListener("click", closeResultModal);

    showMessage(
        isSolved
            ? "Sudoku solved correctly!"
            : "The Sudoku is complete, but it contains incorrect numbers.",
        isSolved ? "success" : "error"
    );
}


function closeResultModal() {

    document.getElementById("result-overlay")?.remove();
    resultModalOpen = false;
}


// ==========================================
// 23. ACTUALIZAR PROGRESO
// ==========================================

function updateProgress() {

    if (!currentBoard || !originalBoard) {

        progressElement.textContent = "0%";

        return;
    }

    let editableCells = 0;
    let completedCells = 0;

    for (let row = 0; row < 9; row++) {

        for (let column = 0; column < 9; column++) {

            if (originalBoard[row][column] === null) {

                editableCells++;

                if (currentBoard[row][column] !== null) {
                    completedCells++;
                }
            }
        }
    }

    const percentage = editableCells === 0
        ? 100
        : Math.round(
            (completedCells / editableCells) * 100
        );

    progressElement.textContent = `${percentage}%`;
}


// ==========================================
// 24. REINICIAR TABLERO
// ==========================================

function resetBoard() {

    if (!originalBoard) {
        return;
    }

    resetSolverState();

    currentBoard = originalBoard.map(row => [...row]);

    selectedCell = null;

    closeResultModal();
    renderBoard();

    showMessage(
        "Board reset successfully.",
        "info"
    );
}


// ==========================================
// 25. MENSAJES
// ==========================================

function showMessage(message, type) {

    messageElement.textContent = message;

    messageElement.className =
        `game-message ${type}`;
}


// ==========================================
// 26. EVENTOS
// ==========================================

generateButton.addEventListener(
    "click",
    generateSudoku
);

solveButton.addEventListener(
    "click",
    solveSudokuLogically
);

nextStepButton.addEventListener(
    "click",
    nextLogicalStep
);

autoplayButton.addEventListener(
    "click",
    startAutoplay
);

stopButton.addEventListener(
    "click",
    stopAutoplay
);

resetButton.addEventListener(
    "click",
    resetBoard
);


// Teclado numerico.

numberButtons.forEach(button => {

    button.addEventListener("click", () => {

        if (button.classList.contains("erase-button")) {

            eraseNumber();

        } else {

            enterNumber(Number(button.textContent));

        }
    });
});


// Entrada mediante teclado.

document.addEventListener("keydown", event => {

    const activeElement = document.activeElement;

    if (
        activeElement.tagName === "INPUT" ||
        activeElement.tagName === "SELECT" ||
        activeElement.tagName === "TEXTAREA"
    ) {
        return;
    }

    if (event.key >= "1" && event.key <= "9") {

        enterNumber(Number(event.key));
    }

    if (
        event.key === "Backspace" ||
        event.key === "Delete"
    ) {

        eraseNumber();
    }
});


// ==========================================
// 27. INICIALIZACION
// ==========================================

createBoard();
