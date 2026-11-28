package com.igormaznitsa.jprol.data;

import java.util.stream.Stream;

/**
 * A term whose ordinary term operations are not supported.
 */
public abstract class SpecialTerm extends Term {
  /**
   * Creates a new SpecialTerm.
   *
   * @param text           atom text, numeric text, or validation text
   * @param sourcePosition source position stored on the created term
   */
  public SpecialTerm(final String text, final SourcePosition sourcePosition) {
    super(text, sourcePosition);
  }

  /**
   * Throws the failure used when this term does not support the requested operation.
   *
   * @param <T> type parameter
   * @return the result
   */
  protected static <T> T throwUnsupportedException() {
    throw new UnsupportedOperationException("Unsupported in special terms");
  }

  @Override
  public final Stream<Term> stream() {
    return throwUnsupportedException();
  }

  @Override
  public final boolean isUnifiableWith(final Term target) {
    return throwUnsupportedException();
  }

  @Override
  public final boolean unifyWith(final Term other) {
    return throwUnsupportedException();
  }
}
