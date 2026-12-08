@story:org-article-style @domain:authoring/org @priority:should @status:done
Feature: Write in a quiet article palette without losing outline depth
  As an Org author reading and revising a long document
  I want an editorial type scale and muted heading-level cues
  So that I can tell where I am in the outline without colour-coded headings

  @wireframe:org-article-style.svg
  Scenario: Read and revise an article in a centered prose window
    Given I have an unindented Org document with headings, prose and a link open in graphical Emacs
    When I toggle Article style in that buffer
    Then the title and headings use one quiet green ink distinct from the prose
    And heading levels differ by size and weight rather than by colour
    And muted H labels sit at the inside edge of the existing left margin
    And links use the article accent while other buffers keep their existing appearance
    When I promote or demote a heading
    Then its label shows its new depth
    When I resize the window but it still has room for the label
    Then the label remains next to its heading
    When I toggle Article style off
    Then ordinary heading marks, fonts and colours return

  @wireframe:org-article-style-narrow.svg
  Scenario: Recognize heading levels without a wide left margin
    Given Article style is active
    When the window becomes too narrow for a gutter label
    Then the level label appears directly before the heading instead of being clipped
    And I can still fold and reopen the section
