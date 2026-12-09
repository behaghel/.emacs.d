@story:prose-symbols @domain:authoring/prose @priority:should @status:done
Feature: Write the same symbol that readers will see
  As an Org author
  I want an easy way to expand ASCII shorthand to Unicode
  So that the symbol I see is the text I save, copy and export

  @wireframe:prose-symbols.svg
  Scenario: Expand one shorthand without leaving Insert state
    Given I typed -> in an Org paragraph and point is just after it
    When I press M-+ or C-c u
    Then the buffer contains a real right arrow and point stays just after it
    And a local export of that paragraph preserves the arrow
    When I undo the expansion
    Then the original shorthand returns

  @wireframe:prose-symbols.svg
  Scenario: Leave literal examples alone
    Given point is just after -> inside a literal Org code example
    When I invoke symbol expansion
    Then the command reports that the context is not prose
    And the source and displayed code remain unchanged

  @wireframe:prose-symbols-region.svg
  Scenario: Expand complete shorthands in an active selection
    Given I selected part of a document containing prose shorthands and a literal Org code example
    When I press M-+ or C-c u
    Then every complete shorthand in the selected prose becomes its Unicode symbol
    And code, partial tokens and text outside the selection remain unchanged
    When I undo the expansion
    Then one undo restores all replaced shorthands
