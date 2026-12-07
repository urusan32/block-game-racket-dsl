Feature: Moving pieces sideways
  Left and Right move the piece one column. Holding the key repeats the
  move after 170 ms, then every 50 ms.

  Background:
    Given the pieces come in the order "O"
    And a new game

  Scenario: Pressing left moves the piece one column
    When I press "left"
    Then the current piece is in columns 3 to 4
    And the sound "move" is played

  Scenario: Pressing right moves the piece one column
    When I press "right"
    Then the current piece is in columns 5 to 6

  Scenario: The walls stop the piece
    When I press "left" 10 times
    Then the current piece is in columns 0 to 1
    When I press "left"
    Then the current piece is in columns 0 to 1
    And no sound is played

  Scenario: Holding a key does not repeat before the delay
    When I hold "left" for 169 ms
    Then the current piece is in columns 3 to 4

  Scenario Outline: Holding a key repeats the move
    When I hold "right" for <ms> ms
    Then the current piece is in columns <first> to <last>

    Examples:
      | ms  | first | last |
      | 170 | 6     | 7    |
      | 219 | 6     | 7    |
      | 220 | 7     | 8    |
      | 270 | 8     | 9    |
      | 900 | 8     | 9    |

  Scenario: Releasing the key stops the repeat
    When I hold "left"
    And 100 ms pass
    And I release "left"
    And 300 ms pass
    Then the current piece is in columns 3 to 4

  Scenario: The stack blocks sideways movement
    Given the bottom rows of the board are:
      """
      ..##......
      ..##......
      """
    When 18 gravity ticks pass
    And I press "left"
    Then the current piece is in columns 4 to 5
    And the current piece is in rows 18 to 19
