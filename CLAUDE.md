# Block Game

An original falling-block puzzle game.
`design.txt` is the spec. When a game rule changes, update `design.txt` and the
feature files along with the code.

## Working with the user

- Don't install packages. Tell the user what to run (e.g. `sudo apt install ...`).
- Tests are high-level Gherkin scenarios. Add or change scenarios for any rule change.
- Commit only when asked.
- Keep it original: no "Tetris" name and no recognizable existing music or artwork.


## Commands

- Run the game: `racket main.rkt`
- Run the tests: `raco make main.rkt tests/run.rkt && racket tests/run.rkt`
  (or a single file: `racket tests/run.rkt features/rotation.feature`)
- Build an executable: `raco exe -o block-game main.rkt`
