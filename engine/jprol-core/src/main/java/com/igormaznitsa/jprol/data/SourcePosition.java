package com.igormaznitsa.jprol.data;

/**
 * Line and column of a term in the text that was consulted.
 */
public final class SourcePosition {

  /**
   * Position used when a term was not read from source text.
   */
  public static final SourcePosition UNKNOWN = new SourcePosition(-1, -1);

  private final int line;
  private final int position;

  private SourcePosition(final int line, final int position) {
    this.line = line;
    this.position = position;
  }

  /**
   * Position at the given line and column.
   *
   * @param line     one-based line
   * @param position one-based column
   * @return the result
   */
  public static SourcePosition positionOf(final int line, final int position) {
    if (line < 0 || position < 0) {
      return UNKNOWN;
    } else {
      return new SourcePosition(line, position);
    }
  }

  /**
   * Whether this position is unknown.
   *
   * @return {@code true} when the condition holds
   */
  public boolean isUnknown() {
    return this == UNKNOWN;
  }

  /**
   * Get the line of this position.
   *
   * @return the line of this position
   */
  public int getLine() {
    return this.line;
  }

  /**
   * Get the position of this position.
   *
   * @return the position of this position
   */
  public int getPosition() {
    return this.position;
  }

  @Override
  public String toString() {
    if (this.isUnknown()) {
      return "UNKNOWN";
    } else {
      return Integer.toString(this.line) + ':' + this.position;
    }
  }
}
