@story:org-proportional-reading @domain:authoring/org @priority:must @status:done
Feature: Read Org prose and its context in the same typeface
  As an Org author reading or reviewing a document
  I want proportional prose in the document and its side panel
  So that I can read both comfortably without losing alignment in tables and code

  Out of scope: changes to frame layout, agenda views, terminal typography,
  bottom views, note storage or exported documents.

  @wireframe:org-proportional-reading.svg
  Scenario: Read a document alongside notes and review comments
    Given I visit an Org document with prose, a table, a code block and a sidenote in graphical Emacs
    When I open its right-hand context panel
    Then the document prose and panel text use the configured proportional typeface
    And the source table and code stay monospaced
    And the panel still wraps and navigates to its source without modifying the document
