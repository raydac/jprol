package com.igormaznitsa.jprol.exceptions;

import com.igormaznitsa.jprol.logic.JProlChoicePoint;

/**
 * Failure raised when a proof exceeds {@code max_prove_stack_depth}.
 */
public class ProlChoicePointStackOverflowException extends ProlChoicePointInterruptedException {

  /**
   * Creates a new ProlChoicePointStackOverflowException.
   *
   * @param text        atom text, numeric text, or validation text
   * @param choicePoint choice point proving this goal
   */
  public ProlChoicePointStackOverflowException(final String text,
                                               final JProlChoicePoint choicePoint) {
    super(text, choicePoint);
  }

}
