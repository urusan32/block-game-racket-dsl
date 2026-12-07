Feature: High scores
  The top 10 scores are kept in scores.txt, one "INITIALS SCORE LEVEL" per
  line. A score that makes the top 10 is entered with three initials.

  Scenario: Entering initials for a new high score
    Given there is no high score file
    And the game ended with a score of 1200 at level 2
    Then the screen is "game over"
    And the player is asked for initials
    When I type "abc"
    Then the initials entered so far are "ABC"
    When I press "Backspace"
    Then the initials entered so far are "AB"
    When I type "z"
    And I press "Enter"
    Then the screen is "high scores"
    And the high score list is:
      | initials | score | level |
      | ABZ      | 1200  | 2     |
    And entry 1 of the high score list is highlighted
    And the high score file contains:
      """
      ABZ 1200 2
      """
    When I press "Enter"
    Then the screen is "main menu"

  Scenario: Initials are three letters
    Given the game ended with a score of 300 at level 0
    When I type "a1b-c"
    Then the initials entered so far are "ABC"
    When I type "d"
    Then the initials entered so far are "ABC"

  Scenario: Enter waits for all three initials
    Given the game ended with a score of 300 at level 0
    When I type "ab"
    And I press "Enter"
    Then the screen is "game over"
    And the high score file is not written

  Scenario: A new score goes in order and the 11th entry drops off
    Given the high score file contains:
      """
      AAA 1000 9
      BBB 900 8
      CCC 800 7
      DDD 700 6
      EEE 600 5
      FFF 500 4
      GGG 400 3
      HHH 300 2
      III 200 1
      JJJ 100 0
      """
    And the game ended with a score of 550 at level 4
    Then the player is asked for initials
    When I type "new"
    And I press "Enter"
    Then entry 6 of the high score list is highlighted
    And the high score file contains:
      """
      AAA 1000 9
      BBB 900 8
      CCC 800 7
      DDD 700 6
      EEE 600 5
      NEW 550 4
      FFF 500 4
      GGG 400 3
      HHH 300 2
      III 200 1
      """

  Scenario: A new score equal to an existing one goes below it
    Given the high score list is:
      | initials | score | level |
      | AAA      | 500   | 3     |
      | BBB      | 200   | 1     |
    And the game ended with a score of 500 at level 2
    When I type "new"
    And I press "Enter"
    Then the high score list is:
      | initials | score | level |
      | AAA      | 500   | 3     |
      | NEW      | 500   | 2     |
      | BBB      | 200   | 1     |
    And entry 2 of the high score list is highlighted

  Scenario: A score that doesn't make the top 10
    Given the high score list is:
      | initials | score | level |
      | AAA      | 1000  | 1     |
      | BBB      | 900   | 1     |
      | CCC      | 800   | 1     |
      | DDD      | 700   | 1     |
      | EEE      | 600   | 1     |
      | FFF      | 500   | 1     |
      | GGG      | 400   | 1     |
      | HHH      | 300   | 1     |
      | III      | 200   | 1     |
      | JJJ      | 100   | 1     |
    And the game ended with a score of 100 at level 0
    Then the player is not asked for initials
    When I press "Esc"
    Then the screen is "main menu"
    And the high score file is not written

  Scenario: A missing high score file means an empty list
    Given there is no high score file
    Then the high score list is empty

  Scenario: Lines that can't be read are skipped
    Given the high score file contains:
      """
      AAA 300 2
      this line is broken
      BBB 900 5
      CC 100 1
      DDD 50x 1
      EEE 100 1
      """
    Then the high score list is:
      | initials | score | level |
      | BBB      | 900   | 5     |
      | AAA      | 300   | 2     |
      | EEE      | 100   | 1     |

  Scenario: Only the top 10 entries of a long file are kept
    Given the high score file contains:
      """
      KKK 50 0
      AAA 1000 9
      BBB 900 8
      CCC 800 7
      DDD 700 6
      EEE 600 5
      FFF 500 4
      GGG 400 3
      HHH 300 2
      III 200 1
      JJJ 100 0
      """
    Then the high score list is:
      | initials | score | level |
      | AAA      | 1000  | 9     |
      | BBB      | 900   | 8     |
      | CCC      | 800   | 7     |
      | DDD      | 700   | 6     |
      | EEE      | 600   | 5     |
      | FFF      | 500   | 4     |
      | GGG      | 400   | 3     |
      | HHH      | 300   | 2     |
      | III      | 200   | 1     |
      | JJJ      | 100   | 0     |

  Scenario: Viewing the high scores from the main menu
    When I choose "High Scores" from the main menu
    Then the screen is "high scores"
    When I press "Esc"
    Then the screen is "main menu"
