package com.igormaznitsa.jprol.exceptions;

import com.igormaznitsa.jprol.data.SourcePosition;

/**
 * Exception shows that a JProl context process expectedly aborted.
 *
 * @since 3.0.0
 */
public class ProlAbortExecutionException extends ProlInterruptException {

  /**
   * Status code passed to abort.
   */
  private final long status;

  /**
   * Creates a new ProlAbortExecutionException.
   */
  public ProlAbortExecutionException() {
    super("Aborted.", null, null);
    this.status = 0L;
  }

  /**
   * Creates a new ProlAbortExecutionException.
   *
   * @param status status code passed to abort or halt
   */
  public ProlAbortExecutionException(final long status) {
    super("Aborted.", null, null);
    this.status = status;
  }

  /**
   * Creates a new ProlAbortExecutionException.
   *
   * @param cause          underlying failure
   * @param status         status code passed to abort or halt
   * @param sourcePosition source position stored on the created term
   */
  public ProlAbortExecutionException(final String cause, final long status,
                                     final SourcePosition sourcePosition) {
    super(cause, null, sourcePosition);
    this.status = status;
  }

  /**
   * Status code passed to {@code abort}.
   *
   * @return the result
   */
  public long getStatus() {
    return this.status;
  }

}
