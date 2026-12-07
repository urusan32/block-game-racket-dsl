Feature: Ghost piece
  A ghost piece shows where the falling piece would land with a hard drop:
  the same shape and columns, moved straight down as far as it can go. It
  follows the piece as it moves, rotates and falls.

  Background:
    Given the pieces come in the order "O"
    And a new game

  Scenario: On an empty board the ghost rests on the floor
    Then the ghost piece is in rows 18 to 19
    And the ghost piece is in columns 4 to 5
    And the ghost piece has the same shape as the current piece

  Scenario: The ghost rests on top of the stack
    Given the bottom rows of the board are:
      """
      ....##....
      ....##....
      ....##....
      """
    Then the ghost piece is in rows 15 to 16
    And the ghost piece is in columns 4 to 5

  Scenario: The ghost follows sideways movement
    Given the bottom rows of the board are:
      """
      ....##....
      ....##....
      ....##....
      """
    When I press "right" 2 times
    Then the ghost piece is in columns 6 to 7
    And the ghost piece is in rows 18 to 19

  Scenario: The ghost follows rotation
    Given the current piece is "I"
    When 1 gravity tick passes
    And I press "x"
    Then the ghost piece has the same shape as the current piece
    And the ghost piece is in rows 16 to 19

  Scenario: The ghost stays put while the piece falls
    When 10 gravity ticks pass
    Then the current piece is in rows 10 to 11
    And the ghost piece is in rows 18 to 19

  Scenario: The ghost matches the piece once it has landed
    When 18 gravity ticks pass
    Then the ghost piece is in rows 18 to 19
    And the current piece is in rows 18 to 19

  Scenario: The ghost marks where a hard drop places the piece
    Given the bottom rows of the board are:
      """
      ......#...
      ......#...
      """
    When I press "right"
    Then the ghost piece is in rows 16 to 17
    And the ghost piece is in columns 5 to 6
    When I press "space"
    Then the bottom rows of the board are:
      """
      .....##...
      .....##...
      ......#...
      ......#...
      """

  Scenario: There is no ghost once the game is over
    When the stack reaches the top
    Then there is no ghost piece
