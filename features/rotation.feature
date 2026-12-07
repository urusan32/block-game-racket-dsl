Feature: Rotation
  Z rotates counter-clockwise, X and Up rotate clockwise. If the rotated
  piece doesn't fit, it is tried shifted by 0, -1, +1, -2, +2 columns; if
  none fit, nothing happens. The top of the board blocks rotation.

  Scenario: Rotating clockwise
    Given the pieces come in the order "T"
    And a new game
    When I press "x"
    Then the top rows of the board are:
      """
      ....@.....
      ....@@....
      ....@.....
      """
    And the sound "rotate" is played

  Scenario: Up also rotates clockwise
    Given the pieces come in the order "T"
    And a new game
    When I press "up"
    Then the top rows of the board are:
      """
      ....@.....
      ....@@....
      ....@.....
      """

  Scenario: Rotating counter-clockwise
    Given the pieces come in the order "T"
    And a new game
    When I press "z"
    Then the top rows of the board are:
      """
      ....@.....
      ...@@.....
      ....@.....
      """

  Scenario: Four turns bring the piece back
    Given the pieces come in the order "L"
    And a new game
    When I press "x" 4 times
    Then the top rows of the board are:
      """
      .....@....
      ...@@@....
      """

  Scenario: An I piece can't stand upright until it has fallen one row
    Given the pieces come in the order "I"
    And a new game
    When I press "x"
    Then the top rows of the board are:
      """
      ...@@@@...
      ..........
      """
    And no sound is played
    When 1 gravity tick passes
    And I press "x"
    Then the top rows of the board are:
      """
      .....@....
      .....@....
      .....@....
      .....@....
      """

  Scenario: A rotation against the left wall is shifted right
    Given the pieces come in the order "T"
    And a new game
    When I press "x"
    And I press "left" 5 times
    Then the current piece is in columns 0 to 1
    When I press "x"
    Then the top rows of the board are:
      """
      ..........
      @@@.......
      .@........
      """

  Scenario: Shifting left is tried before shifting right
    Given the pieces come in the order "T"
    And a new game
    And the top rows of the board are:
      """
      ..........
      ..........
      ....#.....
      """
    When I press "x"
    Then the top rows of the board are:
      """
      ...@......
      ...@@.....
      ...@#.....
      """

  Scenario: A rotation against the right wall is shifted left
    Given the pieces come in the order "I"
    And a new game
    When 1 gravity tick passes
    And I press "x"
    And I press "right" 4 times
    Then the current piece is in columns 9 to 9
    When I press "x"
    Then the top rows of the board are:
      """
      ..........
      ..........
      ......@@@@
      """

  Scenario: A rotation that fits nowhere does nothing
    Given the pieces come in the order "T"
    And a new game
    And the top rows of the board are:
      """
      ..........
      ..........
      .#########
      """
    When I press "x"
    Then the top rows of the board are:
      """
      ....@.....
      ...@@@....
      .#########
      """
    And no sound is played
