# Sudoku — Terminal Edition

A keyboard-driven Sudoku game for the terminal, built with Haskell and Brick.

Made by **Aditya Dev**, **Sandip Kumar Yadav**, and **Younes Slaoui**.

---

## Requirements

- [Haskell Stack](https://docs.haskellstack.org/)

```bash
# macOS
brew install haskell-stack

# Linux
curl -sSL https://get.haskellstack.org/ | sh
```

---

## Setup

```bash
git clone https://github.com/your-username/sudoku-project.git
cd sudoku-project
stack build
```

First build takes a few minutes — it downloads GHC and all dependencies.

---

## Run

```bash
stack run
```

Recommended terminal size: **80×24 or larger**.

---

## How to Play

Fill the 9×9 grid so every row, column, and 3×3 box contains the digits 1–9 exactly once.

| Key | Action |
|-----|--------|
| Arrow keys | Move cursor |
| `1`–`9` | Enter a number |
| `0` | Clear a cell |
| `H` | Hint (3 per game) |
| `S` | Show solution |
| `B` | Hide solution |
| `R` | Reset board |
| `P` | Pause / Resume |
| `Q` | Quit to menu |

---

## Difficulty

| Level | Clues | Multiplier |
|-------|-------|------------|
| Very Easy | 50–55 | 1× |
| Easy | 36–45 | 1.5× |
| Medium | 27–35 | 2× |
| Hard | 17–26 | 3× |

---

## Scoring

```
score = (10000 / (seconds + 1) - mistakes × 50) × multiplier
```

Scores are saved and shown on the leaderboard, grouped by difficulty.

---

## Project Structure

```
app/
  Main.hs       — UI and event handling
src/
  Board.hs      — Board logic and rendering
  Difficulty.hs — Difficulty settings
  Generator.hs  — Puzzle generation
  Solver.hs     — Solver and hint engine
  Scores.hs     — Scoring and leaderboard
  Utils.hs      — Profiles and session saving
```

---

## Notes

- Progress is auto-saved after every move and restored on next launch.
- The timer starts on your first move, not when the board loads.
- Every puzzle is guaranteed to have exactly one solution.
