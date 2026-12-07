Feature: Falling and locking
  Pieces fall one row per gravity tick. A piece locks on a gravity tick
  where it can't move down, so until then it can still slide and rotate.

  Background:
    Given the pieces come in the order "O"
    And a new game

  Scenario: The piece falls one row per gravity tick
    When 799 ms pass
    Then the current piece is in rows 0 to 1
    When 1 ms passes
    Then the current piece is in rows 1 to 2

  Scenario: A piece locks on the tick after it lands
    When 18 gravity ticks pass
    Then the current piece is in rows 18 to 19
    When 799 ms pass
    Then the current piece is in rows 18 to 19
    When 1 ms passes
    Then the bottom rows of the board are:
      """
      ....##....
      ....##....
      """
    And the sound "lock" is played
    And the current piece is in rows 0 to 1

  Scenario: A resting piece can still slide off the stack before the next tick
    Given the bottom rows of the board are:
      """
      ######....
      """
    When 17 gravity ticks pass
    Then the current piece is in rows 17 to 18
    When I press "right" 2 times
    And 1 gravity tick passes
    Then the current piece is in rows 18 to 19
    And the current piece is in columns 6 to 7

  Scenario: Soft drop makes the piece fall every 50 ms, scoring 1 point per row
    When I hold "down"
    And 250 ms pass
    Then the current piece is in rows 5 to 6
    And the score is 5
    When I release "down"
    And 50 ms pass
    Then the current piece is in rows 5 to 6
    And the score is 5

  Scenario: Soft drop still locks on a failed tick
    When I hold "down"
    And 900 ms pass
    Then the current piece is in rows 18 to 19
    When 50 ms pass
    Then the bottom rows of the board are:
      """
      ....##....
      ....##....
      """
    And the score is 18

  Scenario: Soft drop ends when the piece locks, even if Down is still held
    When I hold "down"
    And 950 ms pass
    Then the bottom rows of the board are:
      """
      ....##....
      ....##....
      """
    And the current piece is in rows 0 to 1
    And the gravity interval is 800 ms
    When 799 ms pass
    Then the current piece is in rows 0 to 1
    When 1 ms passes
    Then the current piece is in rows 1 to 2

  Scenario: Keyboard auto-repeat of a held Down key doesn't restart soft drop
    When I hold "down"
    And 950 ms pass
    And I hold "down"
    Then the gravity interval is 800 ms

  Scenario: Pressing Down again soft drops the next piece
    When I hold "down"
    And 950 ms pass
    And I release "down"
    And I hold "down"
    Then the gravity interval is 50 ms
    When 250 ms pass
    Then the current piece is in rows 5 to 6

  Scenario: Releasing another key doesn't restart soft drop on the next piece
    When I hold "down"
    And 950 ms pass
    And I press "left"
    Then the gravity interval is 800 ms

  Scenario: Hard drop with Down held doesn't soft drop the next piece
    When I hold "down"
    And I press "space"
    Then the current piece is in rows 0 to 1
    And the gravity interval is 800 ms

  Scenario: Releasing another key while soft dropping keeps the soft drop going
    When I hold "down"
    And I press "left"
    Then the gravity interval is 50 ms

  Scenario: The Down key never hard drops
    When I hold "down"
    And 50 ms pass
    Then the current piece is in rows 1 to 2
    And the bottom rows of the board are:
      """
      ..........
      """

  Scenario: Soft drop shortens the gravity interval to 50 ms
    Then the gravity interval is 800 ms
    When I hold "down"
    Then the gravity interval is 50 ms
    When I release "down"
    Then the gravity interval is 800 ms

  Scenario: Hard drop drops the piece and locks it at once, scoring 2 points per row
    When I press "space"
    Then the bottom rows of the board are:
      """
      ....##....
      ....##....
      """
    And the score is 36
    And the sound "lock" is played
    And the current piece is in rows 0 to 1

  Scenario: The next piece gets a full gravity interval after a hard drop
    When 700 ms pass
    And I press "space"
    And 700 ms pass
    Then the current piece is in rows 0 to 1

  Scenario: Starting a soft drop late in a tick moves the piece only one row at once
    When 700 ms pass
    And I hold "down"
    And 1 ms passes
    Then the current piece is in rows 1 to 2
    And the score is 1
    When 48 ms pass
    Then the current piece is in rows 1 to 2
    When 1 ms passes
    Then the current piece is in rows 2 to 3
