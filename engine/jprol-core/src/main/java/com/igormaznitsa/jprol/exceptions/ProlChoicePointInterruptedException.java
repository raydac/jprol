package com.igormaznitsa.jprol.exceptions;

import com.igormaznitsa.jprol.data.SourcePosition;
import com.igormaznitsa.jprol.logic.JProlChoicePoint;

/**
 * Failure that stops the choice point that was proving when the thread was interrupted.
 */
public class ProlChoicePointInterruptedException extends ProlInterruptException {

  /**
   * Choice point that was proving when the thread was interrupted.
   */
  private final JProlChoicePoint choicePoint;

  /**
   * Creates a new ProlChoicePointInterruptedException.
   *
   * @param text        atom text, numeric text, or validation text
   * @param choicePoint choice point proving this goal
   */
  public ProlChoicePointInterruptedException(final String text,
                                             final JProlChoicePoint choicePoint) {
    super(text, null, choicePoint.getGoalTerm().getSourcePosition());
    this.choicePoint = choicePoint;
  }

  /**
   * Choice point that was proving when the thread was interrupted.
   *
   * @return the result
   */
  public JProlChoicePoint getChoicePoint() {
    return this.choicePoint;
  }

  @Override
  public SourcePosition getSourcePosition() {
    return this.choicePoint == null ? SourcePosition.UNKNOWN :
        this.choicePoint.getGoalTerm().getSourcePosition();
  }
}
