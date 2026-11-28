package com.igormaznitsa.jprol.logic;

/**
 * Failure raised when {@code unlock/1} is used without a matching {@code lock/1} on this
 * thread.
 */
public final class NamedLockOwnerException extends IllegalStateException {

  private static final long serialVersionUID = 1L;

  /**
   * Creates the failure with the message shown to the caller.
   *
   * @param message detail shown with the failure
   */
  public NamedLockOwnerException(final String message) {
    super(message);
  }
}
