@story:org-article-headings @domain:authoring/org @priority:should @status:done
Feature: Read an Org article on one left edge
  As an Org author working on an article
  I want heading titles and paragraphs to share their left edge
  So that the draft reads like a document without losing Org's outline structure

  @wireframe:org-article-headings.svg @happy-path
  Scenario: Compare source headings with flush-left headings
    Given I have an unindented Org document with headings at several levels and body paragraphs
    When I toggle article headings on
    Then the heading text aligns with the body paragraphs at every level
    And heading typography and source text are unchanged
    And no other buffer changes
    When I put point on a heading title with no child headings and press TAB twice
    Then the section folds and reopens
    When I toggle article headings off
    Then the normal heading markers return

  @wireframe:org-article-headings.svg
  Scenario: Choose heading alignment independently of task styling
    Given I have a document with TODO headings and the task styling preview is on
    When I toggle article headings on and then toggle task styling off
    Then the headings remain flush left while the task labels return to their ordinary appearance
