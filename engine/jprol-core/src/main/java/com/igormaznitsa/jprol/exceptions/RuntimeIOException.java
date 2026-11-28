package com.igormaznitsa.jprol.exceptions;

import java.io.IOException;

/**
 * Runtime wrapper for IOException
 *
 * @since 3.0.0
 */
public class RuntimeIOException extends RuntimeException {

  /**
   * Wraps an I/O failure so a predicate can throw it without a checked exception.
   *
   * @param exception I/O failure to wrap
   */
  public RuntimeIOException(final IOException exception) {
    super(exception.getMessage(), exception);
  }

  /**
   * Wraps an I/O failure so a predicate can throw it without a checked exception.
   *
   * @param message   detail shown with the failure
   * @param exception I/O failure to wrap
   */
  public RuntimeIOException(final String message, final IOException exception) {
    super(message, exception);
  }

}
