# ✦ Sudoku — Haskell Engine + Web Frontend

A sophisticated Sudoku game where **all game logic runs in Haskell**, bridged to a polished HTML/CSS/JS frontend via a Node.js server.

## Architecture

```
┌─────────────────┐    HTTP/JSON     ┌──────────────┐    stdin/stdout   ┌──────────────────┐
│  Browser        │ ◄──────────────► │  Node.js     │ ◄───────────────► │  Haskell Engine  │
│  (HTML/CSS/JS)  │                  │  server.js   │                    │  sudoku_engine   │
└─────────────────┘                  └──────────────┘                    └──────────────────┘
```

## Haskell Engine Features

The Haskell engine (`Sudoku.hs`) uses advanced functional programming techniques:

- **Typeclass hierarchy** — `Region` typeclass for `Row`, `Col`, `Box` with polymorphic `cells`
- **Newtypes** — `Row`, `Col`, `Box`, `Digit` for type-safe cell addressing
- **Constraint Propagation (AC-3 style)** — eliminates candidates via peer analysis
- **Hidden Singles** — detects when a digit can only go in one cell of a region
- **MRV Heuristic Backtracking** — picks the cell with fewest candidates first (Minimum Remaining Values)
- **State Monad** — LCG random number generator threaded through puzzle generation
- **Puzzle Generator** — fills grid with backtracking + hole-digging that preserves unique solutions
- **Hint System** — classifies hints as `NakedSingle` or `HiddenSingle` with explanations
- **JSON protocol** — manual serialization for zero external dependencies

## Haskell Concepts Used

| Concept | Where Used |
|---------|-----------|
| Newtypes | `Row`, `Col`, `Box`, `Digit`, `RNG` |
| Typeclasses | `Region` with `cells` method |
| `Maybe` monad | Solver returns `Maybe Grid` |
| List comprehensions | Peer computation, candidate filtering |
| Pattern matching | Command dispatch, hint classification |
| Higher-order functions | `foldl`, `minimumBy`, `mapMaybe` |
| `State`-style threading | RNG passed through generation |
| `ScopedTypeVariables` | In constraint propagation |

## Project Structure

```
sudoku/
├── haskell/
│   ├── Sudoku.hs          # Advanced Haskell engine (all logic)
│   └── sudoku_engine      # Compiled binary
└── web/
    ├── server.js          # Node.js HTTP bridge
    └── index.html         # Frontend (HTML + CSS + JS)
```

## Setup & Run

### 1. Compile Haskell
```bash
cd haskell
ghc -O2 -o sudoku_engine Sudoku.hs
```

### 2. Start Node server
```bash
cd web
node server.js
```

### 3. Open browser
```
http://localhost:3000
```

## API Protocol

The Haskell engine communicates via stdin/stdout with one JSON response per line:

| Command | Description |
|---------|-------------|
| `generate <seed> <difficulty>` | Generate puzzle + solution |
| `solve <81chars>` | Solve a puzzle string |
| `hint <81chars>` | Find the easiest next move |
| `validate <81chars>` | Check validity/completion |
| `candidates <81chars>` | Compute all candidates |

## Keyboard Shortcuts

| Key | Action |
|-----|--------|
| `1–9` | Input digit |
| `Backspace/Delete` | Erase cell |
| `Arrow keys` | Navigate grid |
| `H` | Get hint |
| `Escape` | Deselect |

## Frontend Features

- Dark luxury aesthetic with animated gradient background
- Constraint-aware peer highlighting
- Notes/pencil mode for candidates
- Live candidate overlay (fetched from Haskell)
- Animated auto-solve with per-cell delay
- Victory screen with stats
- Timer, error counter, hint counter
- Demo mode (works without server)
