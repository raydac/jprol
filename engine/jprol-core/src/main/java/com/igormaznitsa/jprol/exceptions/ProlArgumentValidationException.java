package com.igormaznitsa.jprol.exceptions;

/**
 * Failure raised when a library predicate is called with arguments that fail its declared
 * check.
 */
public class ProlArgumentValidationException extends ProlException {
  /**
   * Creates a new ProlArgumentValidationException.
   *
   * @param cause underlying failure
   */
  public ProlArgumentValidationException(final Throwable cause) {
    this(null, cause);
  }

  /**
   * Creates a new ProlArgumentValidationException.
   *
   * @param message detail shown with the failure
   * @param cause   underlying failure
   */
  public ProlArgumentValidationException(final String message, final Throwable cause) {
    super(message, cause);
  }

  /**
   * Creates a new ProlArgumentValidationException.
   *
   * @param message detail shown with the failure
   */
  public ProlArgumentValidationException(final String message) {
    this(message, null);
  }

  /**
   * Creates a new ProlArgumentValidationException.
   */
  public ProlArgumentValidationException() {
    this("Detected argument violating rules");
  }
}
