Feature: Sound effects and music
  Sound effects play for moving, rotating, locking, clearing lines (a
  special one for 4 lines), levelling up and game over. One theme plays in
  the menus and another during play.

  Scenario: Moving plays a sound
    Given the pieces come in the order "T"
    And a new game
    When I press "right"
    Then the sound "move" is played

  Scenario: Rotating plays a sound
    Given the pieces come in the order "T"
    And a new game
    When I press "z"
    Then the sound "rotate" is played

  Scenario: Locking without clearing plays only the lock sound
    Given the pieces come in the order "T"
    And a new game
    When I press "space"
    Then the sound "lock" is played
    And the sound "clear" is not played
    And the sound "clear-4" is not played

  Scenario: Game over stops the music and plays a sound
    Given the pieces come in the order "T"
    And a new game
    Then the music is "game-theme"
    When the stack reaches the top
    Then the sound "game-over" is played
    And no music plays

  Scenario: The menu theme plays on the menu screens
    Then the music is "menu-theme"
    When I choose "High Scores" from the main menu
    Then the music is "menu-theme"
