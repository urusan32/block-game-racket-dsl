# Block Game

An original falling-block puzzle game, written in Racket using a small
domain-specific language made for the game. See `design.txt` for the rules.

## Requirements

    sudo apt install racket

Audio uses `pacat` (PulseAudio/PipeWire) or `aplay` (ALSA), if available.

## Playing

    racket main.rkt

or build a standalone executable:

    raco exe -o block-game main.rkt
    ./block-game

Controls: Left/Right move, Down soft drop, Space hard drop, Z/X (or Up)
rotate, Esc or P pause (Q quits to the menu while paused).

High scores are saved to `scores.txt` next to the game.

## Tests

The tests are Gherkin scenarios in `features/`:

    raco make main.rkt tests/run.rkt
    racket tests/run.rkt
