Feature: Pieces and spawning
  The seven four-block shapes are dealt with a "bag of 7" randomizer and
  appear horizontally centred in the top two rows.

  Scenario: Every group of seven pieces holds each shape once
    When 70 pieces are dealt
    Then every group of 7 dealt pieces contains each shape exactly once
    And the dealt pieces are not all in the same order

  Scenario Outline: Pieces spawn centred in the top two rows
    Given the pieces come in the order "<piece>"
    And a new game
    Then the current piece is "<piece>"
    And the current piece is in columns <first> to <last>
    And the current piece is in rows 0 to <bottom>

    Examples:
      | piece | first | last | bottom |
      | I     | 3     | 6    | 0      |
      | O     | 4     | 5    | 1      |
      | T     | 3     | 5    | 1      |
      | S     | 3     | 5    | 1      |
      | Z     | 3     | 5    | 1      |
      | J     | 3     | 5    | 1      |
      | L     | 3     | 5    | 1      |

  Scenario: The starting rotation of a T
    Given the pieces come in the order "T"
    And a new game
    Then the top rows of the board are:
      """
      ....@.....
      ...@@@....
      ..........
      """

  Scenario: The next piece is shown and released after a lock
    Given the pieces come in the order "T O I"
    And a new game
    Then the current piece is "T"
    And the next piece is "O"
    When I press "space"
    Then the current piece is "O"
    And the next piece is "I"

  Scenario Outline: A blocked start position is moved sideways
    Given the pieces come in the order "T"
    And a new game
    And the top rows of the board are:
      """
      <blocked>
      <blocked>
      """
    And the current piece is "O"
    Then the current piece is in columns <first> to <last>
    And the current piece is in rows 0 to 1

    Examples:
      | blocked    | first | last |
      | ....#..... | 5     | 6    |
      | .....#.... | 3     | 4    |
      | ...###.... | 6     | 7    |
      | #######... | 7     | 8    |

  Scenario: The game ends when no start position is free
    Given the pieces come in the order "T"
    And a new game
    And the top rows of the board are:
      """
      #.#.#.#.#.
      .#.#.#.#.#
      """
    And the current piece is "O"
    Then the game is over
    And the screen is "game over"

  Scenario: The game ends when the stack reaches the top
    Given the pieces come in the order "O"
    And a new game
    When the stack reaches the top
    Then the game is over
    And the sound "game-over" is played
