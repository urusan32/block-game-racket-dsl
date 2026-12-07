Feature: Line clears, scoring and levels
  Full rows are cleared and the rows above move down. Clearing 1, 2, 3 or 4
  lines at once scores 100, 300, 500 or 800 points times (level + 1), using
  the level before the clear. The level goes up every 10 lines.

  The I piece is stood upright in the last column and hard dropped; the
  hard drop itself is worth 32 points (16 rows).

  Scenario Outline: Clearing lines
    Given the pieces come in the order "I"
    And a new game
    And the bottom <lines> rows are full except column 9
    When 1 gravity tick passes
    And I press "x"
    And I press "right" 4 times
    And I press "space"
    Then the lines cleared count is <lines>
    And the score is <score>
    And the sound "<sound>" is played

    Examples:
      | lines | score | sound   |
      | 1     | 132   | clear   |
      | 2     | 332   | clear   |
      | 3     | 532   | clear   |
      | 4     | 832   | clear-4 |

  Scenario: Rows above a cleared line move down
    Given the pieces come in the order "I"
    And a new game
    And the bottom rows of the board are:
      """
      #.........
      #########.
      """
    When 1 gravity tick passes
    And I press "x"
    And I press "right" 4 times
    And I press "space"
    Then the bottom rows of the board are:
      """
      .........#
      .........#
      #........#
      """

  Scenario: Line clear points are multiplied by the level plus one
    Given the pieces come in the order "I"
    And a new game at level 3
    And the bottom 2 rows are full except column 9
    When 1 gravity tick passes
    And I press "x"
    And I press "right" 4 times
    And I press "space"
    Then the score is 1232

  Scenario: The level goes up every 10 lines
    Given the pieces come in the order "I"
    And a new game
    And the player has cleared 9 lines
    And the bottom 1 row is full except column 9
    Then the level is 0
    When 1 gravity tick passes
    And I press "x"
    And I press "right" 4 times
    And I press "space"
    Then the lines cleared count is 10
    And the level is 1
    And the sound "level-up" is played

  Scenario: The clear that reaches a new level scores at the old level
    Given the pieces come in the order "I"
    And a new game
    And the player has cleared 8 lines
    And the bottom 2 rows are full except column 9
    When 1 gravity tick passes
    And I press "x"
    And I press "right" 4 times
    And I press "space"
    Then the level is 1
    And the score is 332

  Scenario: Levels count up from the starting level
    Given the pieces come in the order "I"
    And a new game at level 5
    And the player has cleared 9 lines
    And the bottom 1 row is full except column 9
    Then the level is 5
    When 1 gravity tick passes
    And I press "x"
    And I press "right" 4 times
    And I press "space"
    Then the level is 6
    And the score is 632

  Scenario: A new game starts with nothing scored
    Given a new game
    Then the score is 0
    And the level is 0
    And the lines cleared count is 0
