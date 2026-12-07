Feature: Speed
  The gravity interval gets shorter as the level goes up.

  Scenario Outline: Gravity interval by level
    Given a new game
    And the player has cleared <lines> lines
    Then the level is <level>
    And the gravity interval is <ms> ms

    Examples:
      | lines | level | ms  |
      | 0     | 0     | 800 |
      | 10    | 1     | 720 |
      | 20    | 2     | 630 |
      | 30    | 3     | 550 |
      | 40    | 4     | 470 |
      | 50    | 5     | 380 |
      | 60    | 6     | 300 |
      | 70    | 7     | 220 |
      | 80    | 8     | 130 |
      | 90    | 9     | 100 |
      | 100   | 10    | 80  |
      | 120   | 12    | 80  |
      | 130   | 13    | 70  |
      | 150   | 15    | 70  |
      | 160   | 16    | 50  |
      | 290   | 29    | 50  |

  Scenario Outline: Starting at a higher level starts faster
    Given a new game at level <level>
    Then the level is <level>
    And the gravity interval is <ms> ms

    Examples:
      | level | ms  |
      | 0     | 800 |
      | 5     | 380 |
      | 9     | 100 |
