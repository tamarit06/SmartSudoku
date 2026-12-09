
const API_URL = "http://localhost:3000/api/sudoku/generate";

// Elementos del DOM
const boardElement = document.getElementById("sudoku-board");
const difficultySelect = document.getElementById("difficulty");
const generateButton = document.getElementById("generate-button");
const resetButton = document.getElementById("reset-button");

const difficultyLabel = document.getElementById("difficulty-label");
const currentDifficulty = document.getElementById("current-difficulty");
const progressElement = document.getElementById("progress");
const messageElement = document.getElementById("game-message");

const numberButtons = document.querySelectorAll(".number-pad button");

// Estado del juego
let originalBoard = null;
let currentBoard = null;
let selectedCell = null;


// 1. Crear las 81 celdas del tablero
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


// 2. Seleccionar una celda
function selectCell(row, column) {
    if (!currentBoard || originalBoard[row][column] !== null) {
        return;
    }

    selectedCell = { row, column };

    renderBoard();
}


// 3. Mostrar el tablero
function renderBoard() {
    if (!currentBoard) {
        return;
    }

    const cells = boardElement.querySelectorAll(".cell");

    cells.forEach((cell, index) => {
        const row = Math.floor(index / 9);
        const column = index % 9;

        const value = currentBoard[row][column];
        const isOriginal = originalBoard[row][column] !== null;

        cell.textContent = value ?? "";

        cell.classList.toggle("given", isOriginal);
        cell.classList.toggle("user-entry", !isOriginal && value !== null);

        cell.classList.toggle(
            "selected",
            selectedCell?.row === row &&
            selectedCell?.column === column
        );
    });

    updateProgress();
}


// 4. Generar un Sudoku mediante la API
async function generateSudoku() {
    const difficulty = difficultySelect.value;

    generateButton.disabled = true;
    generateButton.textContent = "Generating...";

    showMessage("Generating your Sudoku...", "info");

    try {
        const response = await fetch(API_URL, {
            method: "POST",
            headers: {
                "Content-Type": "application/json"
            },
            body: JSON.stringify({ difficulty })
        });

        const data = await response.json();

        if (!response.ok) {
            throw new Error(
                data.error || data.message || "Could not generate Sudoku"
            );
        }

        validateBoard(data.board);

        originalBoard = data.board.map(row => [...row]);
        currentBoard = data.board.map(row => [...row]);

        selectedCell = null;

        renderBoard();

        const achieved = data.achievedDifficulty ?? "Unknown";

        difficultyLabel.textContent = achieved;
        currentDifficulty.textContent = achieved;

        if (data.status === "exact") {
            showMessage("Sudoku generated successfully!", "success");
        } else {
            showMessage(
                `A Sudoku was generated with difficulty: ${achieved}`,
                "info"
            );
        }

    } catch (error) {
        console.error("Generation error:", error);

        showMessage(
            `Error: ${error.message}. Check that the API is running.`,
            "error"
        );

    } finally {
        generateButton.disabled = false;
        generateButton.innerHTML = 'Generate Sudoku <span>→</span>';
    }
}


// 5. Validar la estructura del tablero recibido
function validateBoard(board) {
    const valid =
        Array.isArray(board) &&
        board.length === 9 &&
        board.every(row =>
            Array.isArray(row) &&
            row.length === 9 &&
            row.every(value =>
                value === null ||
                (Number.isInteger(value) && value >= 1 && value <= 9)
            )
        );

    if (!valid) {
        throw new Error("The API returned an invalid Sudoku board");
    }
}


// 6. Introducir un número en la celda seleccionada
function enterNumber(number) {
    if (!currentBoard || !selectedCell) {
        return;
    }

    const { row, column } = selectedCell;

    // No modificar las pistas originales
    if (originalBoard[row][column] !== null) {
        return;
    }

    currentBoard[row][column] = number;

    renderBoard();
}


// 7. Borrar el contenido de una celda
function eraseNumber() {
    if (!currentBoard || !selectedCell) {
        return;
    }

    const { row, column } = selectedCell;

    if (originalBoard[row][column] !== null) {
        return;
    }

    currentBoard[row][column] = null;

    renderBoard();
}


// 8. Actualizar el progreso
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
        : Math.round((completedCells / editableCells) * 100);

    progressElement.textContent = `${percentage}%`;
}


// 9. Reiniciar el tablero
function resetBoard() {
    if (!originalBoard) {
        return;
    }

    currentBoard = originalBoard.map(row => [...row]);
    selectedCell = null;

    renderBoard();

    showMessage("Board reset successfully.", "info");
}


// 10. Mostrar mensajes al usuario
function showMessage(message, type) {
    if (!messageElement) {
        return;
    }

    messageElement.textContent = message;
    messageElement.className = `game-message ${type}`;
}


// 11. Eventos de los controles
generateButton.addEventListener("click", generateSudoku);

resetButton.addEventListener("click", resetBoard);

numberButtons.forEach(button => {
    button.addEventListener("click", () => {
        if (button.classList.contains("erase-button")) {
            eraseNumber();
        } else {
            enterNumber(Number(button.textContent));
        }
    });
});


// 12. Permitir introducir números desde el teclado
document.addEventListener("keydown", event => {
    if (event.key >= "1" && event.key <= "9") {
        enterNumber(Number(event.key));
    }

    if (event.key === "Backspace" || event.key === "Delete") {
        eraseNumber();
    }
});


// Inicialización
createBoard();
