package com.igormaznitsa.jprol.exceptions;

import com.igormaznitsa.jprol.logic.JProlContext;

/**
 * Thrown if JProl context has caught some exception non-processed on its level.
 *
 * @since 3.2.0
 */
public final class ProlContextUncaughtException extends ProlException {

  /**
   * Context that was active when the failure escaped.
   */
  private final JProlContext source;

  /**
   * Creates a new ProlContextUncaughtException.
   *
   * @param source  Prolog source
   * @param message detail shown with the failure
   * @param cause   underlying failure
   */
  public ProlContextUncaughtException(final JProlContext source, final String message,
                                      final Throwable cause) {
    super(message, cause);
    this.source = source;
  }

  /**
   * Context that was active when the failure escaped.
   *
   * @return the result
   */
  public JProlContext getSource() {
    return this.source;
  }

  @Override
  public String toString() {
    return "ProlContextUncaughtException{" + "source=" + source + ",cause=" + this.getCause() + '}';
  }
}
