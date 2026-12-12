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

  @wireframe:org-article-hierarchy.svg
  Scenario: Compare heading hierarchy with and without section spacing
    Given Article style is active in a graphical editing window
    When I scan an H2 and H3 following prose or another heading
    Then H2 is larger and bolder than H3 in the same ink
    And H2 has a larger gap above it than H3 without padding existing blank lines
    When I turn heading spacing off in this buffer
    Then the extra gaps disappear without changing the type hierarchy or document text

  @wireframe:org-article-style-narrow.svg
  Scenario: Recognize heading levels without a wide left margin
    Given Article style is active
    When the window becomes too narrow for a gutter label
    Then the level label appears directly before the heading instead of being clipped
    And I can still fold and reopen the section

  @wireframe:org-article-style.svg
  Scenario Outline: Open a note or an article with its writing style already active
    Given I have an unindented Org document that is <kind>
    When I first display it in a graphical editing window
    Then I see the Article palette and level labels without invoking a command
    When I toggle Article style off and switch away and back
    Then the buffer remains in ordinary Org presentation for the rest of that visit
    And its source and export settings are unchanged

    Examples:
      | kind                                      |
      | a Denote Org note                         |
      | declared with LATEX_CLASS hub-article     |
