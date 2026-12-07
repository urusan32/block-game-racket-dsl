Feature: Main menu and pausing

  Scenario: The main menu
    Then the screen is "main menu"
    And the main menu items are "Start, High Scores, Options, Exit"
    And the menu selection is "Start"
    And the music is "menu-theme"

  Scenario: Moving through the menu wraps around
    When I press "up"
    Then the menu selection is "Exit"
    When I press "down"
    Then the menu selection is "Start"
    When I press "down" 2 times
    Then the menu selection is "Options"

  Scenario: Start begins a game
    When I choose "Start" from the main menu
    Then the screen is "playing"
    And the play area is shown
    And the music is "game-theme"
    And the score is 0

  Scenario: Exit closes the game
    When I choose "Exit" from the main menu
    Then the game exits

  Scenario: Pausing hides the play area
    Given a new game
    When I press "Esc"
    Then the screen is "paused"
    And the play area is hidden
    And the music is paused
    When I press "Esc"
    Then the screen is "playing"
    And the play area is shown
    And the music is "game-theme"

  Scenario: P also pauses and resumes
    Given a new game
    When I press "p"
    Then the screen is "paused"
    When I press "p"
    Then the screen is "playing"

  Scenario: Nothing moves while paused
    Given the pieces come in the order "O"
    And a new game
    When I press "p"
    And 5000 ms pass
    And I press "left"
    And I press "space"
    And I press "p"
    Then the current piece is in rows 0 to 1
    And the current piece is in columns 4 to 5
    And the score is 0

  Scenario: Q quits from the pause screen to the main menu
    Given a new game
    When I press "Esc"
    And I press "q"
    Then the screen is "main menu"
    And the music is "menu-theme"

  Scenario: Q does nothing while playing
    Given a new game
    When I press "q"
    Then the screen is "playing"

  Scenario: Game over without a high score returns to the main menu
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
    And the game ended with a score of 50 at level 0
    Then the screen is "game over"
    And the player is not asked for initials
    And no music plays
    When I press "Enter"
    Then the screen is "main menu"
