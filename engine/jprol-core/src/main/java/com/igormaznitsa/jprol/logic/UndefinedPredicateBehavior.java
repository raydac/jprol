package com.igormaznitsa.jprol.logic;

import static com.igormaznitsa.jprol.data.Terms.newAtom;
import static java.util.Arrays.stream;

import com.igormaznitsa.jprol.data.Term;
import java.util.Optional;

/**
 * What the engine does when a goal has no matching predicate.
 */
public enum UndefinedPredicateBehavior {
  /**
   * Constant {@code error}.
   */
  ERROR(newAtom("error")),
  /**
   * Constant {@code fail}.
   */
  FAIL(newAtom("fail")),
  /**
   * Constant {@code warning}.
   */
  WARNING(newAtom("warning"));

  private final Term term;

  UndefinedPredicateBehavior(final Term term) {
    this.term = term;
  }

  /**
   * Behavior named by the text, or empty when the text is unknown.
   *
   * @param text atom text, numeric text, or validation text
   * @return the value when present, otherwise empty
   */
  public static Optional<UndefinedPredicateBehavior> find(final String text) {
    return stream(values()).filter(x -> x.term.getText().equals(text)).findFirst();
  }

  @Override
  public String toString() {
    return this.getTerm().getText();
  }

  /**
   * Get the term of this object.
   *
   * @return the term of this object
   */
  public Term getTerm() {
    return this.term;
  }
}
