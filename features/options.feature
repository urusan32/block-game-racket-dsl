Feature: Options
  Music on/off, music volume 0-10, sound effects on/off and starting level
  0-9. Options last until the game is closed.

  Background:
    Given I am on the "options" screen

  Scenario: Default options
    Then the option "Music" is "On"
    And the option "Music volume" is "7"
    And the option "Sound effects" is "On"
    And the option "Starting level" is "0"
    And the selected option is "Music"

  Scenario: Turning the music off
    When I press "Enter"
    Then the option "Music" is "Off"
    And no music plays
    When I press "Enter"
    Then the option "Music" is "On"
    And the music is "menu-theme"

  Scenario: Changing the music volume
    When I press "down"
    And I press "right" 2 times
    Then the option "Music volume" is "9"
    And the music volume is 90%
    When I press "right" 3 times
    Then the option "Music volume" is "10"
    When I press "left" 10 times
    Then the option "Music volume" is "0"
    When I press "left"
    Then the option "Music volume" is "0"

  Scenario: Enter steps a number and wraps around
    When I press "down" 3 times
    Then the selected option is "Starting level"
    When I press "Enter"
    Then the option "Starting level" is "1"
    When I press "left" 2 times
    Then the option "Starting level" is "0"
    When I press "right" 9 times
    Then the option "Starting level" is "9"
    When I press "Enter"
    Then the option "Starting level" is "0"

  Scenario: Turning sound effects off silences the game
    When I press "down" 2 times
    And I press "Enter"
    Then the option "Sound effects" is "Off"
    When I press "Esc"
    And I choose "Start" from the main menu
    And I press "left"
    And I press "x"
    And I press "space"
    Then no sound is played

  Scenario: The starting level is used for new games
    When I press "up"
    Then the selected option is "Starting level"
    When I press "right" 4 times
    And I press "Esc"
    Then the screen is "main menu"
    When I choose "Start" from the main menu
    Then the level is 4

  Scenario: Escape goes back to the main menu
    When I press "Esc"
    Then the screen is "main menu"
