package com.igormaznitsa.jprol.exceptions;

import com.igormaznitsa.jprol.data.SourcePosition;

/**
 * Root abstract exception for context thread interruption exceptions.
 */
public abstract class ProlInterruptException extends ProlException {

  /**
   * Source position of the interrupted goal, when one was recorded.
   */
  private final SourcePosition sourcePosition;

  /**
   * Creates a new ProlInterruptException.
   *
   * @param message        detail shown with the failure
   * @param cause          underlying failure
   * @param sourcePosition source position stored on the created term
   */
  public ProlInterruptException(String message, Throwable cause, SourcePosition sourcePosition) {
    super(message, cause);
    this.sourcePosition = sourcePosition == null ? SourcePosition.UNKNOWN : sourcePosition;
  }

  /**
   * Source position of the goal that was interrupted, when one was recorded.
   *
   * @return the result
   */
  public SourcePosition getSourcePosition() {
    return this.sourcePosition;
  }
}
