#lang s-exp "../dsl/lang.rkt"
;; Block Game, written in the Block Game DSL (see dsl/lang.rkt).
;; The rules here follow design.txt.

(require racket/string)

(title "Block Game")

;; ---------------------------------------------------------------------------
;; Play area and pieces

(board #:columns 10 #:rows 20)

;; Each picture is the starting rotation, drawn inside the piece's square
;; rotation box. Pieces spawn with their top blocks in the top row,
;; horizontally centred.
(piece I #:color "#4fd1c5"
  "...."
  "####"
  "...."
  "....")

(piece O #:color "#f6c344"
  "##"
  "##")

(piece T #:color "#9b6bdf"
  ".#."
  "###"
  "...")

(piece S #:color "#6cc551"
  ".##"
  "##."
  "...")

(piece Z #:color "#ef6461"
  "##."
  ".##"
  "...")

(piece J #:color "#4a7bd8"
  "#.."
  "###"
  "...")

(piece L #:color "#f39237"
  "..#"
  "###"
  "...")

(rotation-kicks 0 -1 +1 -2 +2)

;; ---------------------------------------------------------------------------
;; Timing and scoring

(gravity
  [0 800] [1 720] [2 630] [3 550] [4 470]
  [5 380] [6 300] [7 220] [8 130] [9 100]
  [10 to 12 80]
  [13 to 15 70]
  [16 and-up 50])

(soft-drop #:interval 50 #:points-per-row 1)
(hard-drop #:points-per-row 2)

(line-clears [1 100] [2 300] [3 500] [4 800]
  #:times (+ level 1))

(levels #:lines-per-level 10)

;; ---------------------------------------------------------------------------
;; Controls, menus and options

(controls #:repeat-delay 170 #:repeat-interval 50
  [left   move-left]
  [right  move-right]
  [down   soft-drop]
  [space  hard-drop]
  [z      rotate-ccw]
  [x      rotate-cw]
  [up     rotate-cw]
  [escape pause]
  [p      pause])

(main-menu
  ["Start"       start-game]
  ["High Scores" high-scores]
  ["Options"     options]
  ["Exit"        exit])

(options
  [music          "Music"          on-off on]
  [music-volume   "Music volume"   (0 10) 7]
  [sound-effects  "Sound effects"  on-off on]
  [starting-level "Starting level" (0 9) 0])

(high-scores #:file "scores.txt" #:keep 10)

(colors
  [background "#12141c"]
  [well       "#1a1d29"]
  [grid       "#232738"]
  [frame      "#5a6180"]
  [text       "#e6e8f0"]
  [dim        "#7d8399"]
  [accent     "#ffd166"])

;; ---------------------------------------------------------------------------
;; Sound effects

(sound move      square   0.10 [440 18])
(sound rotate    square   0.10 [660 -> 880 30])
(sound lock      triangle 0.40 [220 -> 110 50])
(sound clear     square   0.14 [523 50] [659 50] [784 90])
(sound clear-4   square   0.15 [523 60] [659 60] [784 60] [1047 60] [rest 20]
                               [1047 -> 1568 220])
(sound level-up  pulse    0.14 [392 70] [523 70] [659 70] [784 160])
(sound game-over square   0.15 [392 160] [370 160] [349 160] [330 -> 196 600])

;; ---------------------------------------------------------------------------
;; Music (original compositions). Notes are NAME:STEPS, one step is a
;; sixteenth note, and bars (|) hold 16 steps.

;; Eighth notes alternating between a low and a high note for a whole bar.
(define (pump low high)
  (string-join (for/list ([i 4]) (format "~a:2 ~a:2" low high))))

(define (bars . bs) (string-join bs " | "))

(song menu-theme #:tempo 96
  [pulse 0.12
   (bars "F5:4 A5:4 C6:6 A5:2"
         "Bb5:4 A5:2 G5:2 F5:8"
         "G5:4 Bb5:4 D6:6 C6:2"
         "A5:4 G5:2 F5:2 G5:8"
         "F5:4 A5:4 C6:4 F6:4"
         "E6:4 D6:2 C6:2 D6:8"
         "C6:4 Bb5:2 A5:2 G5:4 E5:4"
         "F5:12 R:4")]
  [triangle 0.30
   (bars "F3:4 C4:4 A3:4 C4:4"
         "Bb2:4 F3:4 D3:4 F3:4"
         "G2:4 D3:4 Bb2:4 D3:4"
         "C3:4 G3:4 E3:4 G3:4"
         "F3:4 C4:4 A3:4 C4:4"
         "D3:4 A3:4 F3:4 A3:4"
         "Bb2:4 F3:4 C3:4 G3:4"
         "F3:4 C3:4 F2:8")])

(define drum-bar "x:2 R:2 x:1 x:1 R:2 x:2 R:2 x:1 x:1 R:2")

(song game-theme #:tempo 150
  [square 0.10
   (bars "D5:2 F5:2 A5:2 F5:2 D6:4 C6:2 A5:2"
         "Bb5:4 A5:2 G5:2 A5:6 R:2"
         "C6:2 A5:2 F5:2 A5:2 C6:4 D6:2 C6:2"
         "Bb5:2 A5:2 G5:2 E5:2 F5:6 R:2"
         "D5:2 F5:2 A5:2 D6:2 E6:4 F6:2 E6:2"
         "D6:2 C6:2 Bb5:2 A5:2 G5:6 R:2"
         "A5:2 Bb5:2 C6:2 A5:2 G5:2 A5:2 F5:2 E5:2"
         "D5:8 A4:4 D5:4")]
  [triangle 0.32
   (bars (pump "D3" "D4") (pump "Bb2" "Bb3") (pump "F2" "F3") (pump "C3" "C4")
         (pump "D3" "D4") (pump "G2" "G3") (pump "A2" "A3") (pump "D3" "D4"))]
  [noise 0.06
   (apply bars (for/list ([i 8]) drum-bar))])

(music #:menu menu-theme #:playing game-theme)
