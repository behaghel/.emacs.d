@story:org-modern-trial @domain:authoring/org @priority:should @status:done
Feature: Preview task styling in one Org document
  As an Org author scanning a task-heavy document
  I want more visible task states, tags, and checkboxes on demand
  So that I can compare the look without changing my other documents or agenda

  @wireframe:org-modern-trial.svg
  Scenario: Toggle task styling while editing an Org document
    Given I have an Org document with TODO headings, tags, checkboxes, tables, and code
    When I toggle the task styling preview in that buffer
    Then TODO states and tags appear as fixed-pitch labels and checkboxes as symbols
    And heading text and prose keep their existing typefaces
    And bullets, table separators and block delimiters look as they did before
    And no other buffer or saved source changes
    When I toggle the preview off
    Then the buffer returns to its ordinary Org presentation
