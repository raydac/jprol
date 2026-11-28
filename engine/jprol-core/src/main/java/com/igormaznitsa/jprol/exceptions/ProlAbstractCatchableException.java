/*
 * Copyright 2014 Igor Maznitsa (http://www.igormaznitsa.com).
 *
 * Licensed under the Apache License, Version 2.0 (the "License");
 * you may not use this file except in compliance with the License.
 * You may obtain a copy of the License at
 *
 *      http://www.apache.org/licenses/LICENSE-2.0
 *
 * Unless required by applicable law or agreed to in writing, software
 * distributed under the License is distributed on an "AS IS" BASIS,
 * WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
 * See the License for the specific language governing permissions and
 * limitations under the License.
 */

package com.igormaznitsa.jprol.exceptions;

import static com.igormaznitsa.jprol.data.Terms.newAtom;
import static com.igormaznitsa.jprol.data.Terms.newStruct;

import com.igormaznitsa.jprol.data.SourcePosition;
import com.igormaznitsa.jprol.data.Term;
import com.igormaznitsa.jprol.data.TermStruct;
import com.igormaznitsa.jprol.utils.lazy.LazyMap;
import java.util.IdentityHashMap;

/**
 * Prolog error that {@code catch/3} can see as an {@code error/2} ball.
 */
public abstract class ProlAbstractCatchableException extends ProlException {

  static final Term UNDEFINED = newAtom("<undefined>");
  private static final String ERROR_FUNCTOR = "error";
  /**
   * Term that caused this error.
   */
  private final Term culprit;
  /**
   * Source position of the term that caused this error.
   */
  private final SourcePosition sourcePosition;

  /**
   * Creates a new ProlAbstractCatchableException.
   *
   * @param culprit term that caused the error
   */
  public ProlAbstractCatchableException(final Term culprit) {
    this(culprit, culprit.getSourcePosition());
  }

  /**
   * Creates a new ProlAbstractCatchableException.
   *
   * @param culprit        term that caused the error
   * @param sourcePosition source position stored on the created term
   */
  public ProlAbstractCatchableException(final Term culprit, final SourcePosition sourcePosition) {
    this(null, culprit, null, sourcePosition);
  }

  /**
   * Creates a new ProlAbstractCatchableException.
   *
   * @param message detail shown with the failure
   * @param culprit term that caused the error
   */
  public ProlAbstractCatchableException(final String message, final Term culprit) {
    this(message, culprit, null, null);
  }

  /**
   * Creates a new ProlAbstractCatchableException.
   *
   * @param message detail shown with the failure
   * @param culprit term that caused the error
   * @param cause underlying failure
   * @param sourcePosition source position stored on the created term
   */
  public ProlAbstractCatchableException(
      final String message,
      final Term culprit,
      final Throwable cause,
      final SourcePosition sourcePosition
  ) {
    super(message, cause);
    this.culprit =
        culprit == null ? UNDEFINED :
            culprit.cloneAndReplaceVariables(new LazyMap<>(IdentityHashMap::new));
    if (sourcePosition == null) {
      this.sourcePosition = this.culprit.getSourcePosition();
    } else {
      this.sourcePosition = sourcePosition;
    }
  }

  /**
   * Creates a new ProlAbstractCatchableException.
   *
   * @param culprit term that caused the error
   * @param cause underlying failure
   */
  public ProlAbstractCatchableException(final Term culprit, final Throwable cause) {
    this(null, culprit, cause, null);
  }

  /**
   * Get the source position of this object.
   *
   * @return the source position of this object
   */
  public SourcePosition getSourcePosition() {
    return this.sourcePosition;
  }

  /**
   * Get the error term of this object.
   *
   * @return the error term of this object
   */
  public abstract Term getErrorTerm();

  /**
   * Get the culprit of this object.
   *
   * @return the culprit of this object
   */
  public Term getCulprit() {
    return this.culprit.makeClone();
  }

  /**
   * Builds the {@code error/2} ball from the formal error and the context term.
   *
   * @param formal formal part of the error ball
   * @param context engine context for the call
   * @return the result
   */
  protected TermStruct makeErrorStruct(final Term formal, final Term context) {
    return newStruct(ERROR_FUNCTOR, new Term[] {formal, context}, SourcePosition.UNKNOWN);
  }

  /**
   * Term carried as the ball of this error.
   *
   * @return the result
   */
  public Term getBall() {
    return this.getAsStruct();
  }

  /**
   * This error as the Prolog ball {@code catch/3} receives.
   *
   * @return the result
   */
  public abstract TermStruct getAsStruct();

  @Override
  public String toString() {
    return this.getClass().getSimpleName() + '{'
        + "culprit=" + this.culprit
        + ", sourcePosition=" + this.sourcePosition
        + (this.getMessage() == null ? "" : ", message=\"" + this.getMessage() + '\"') + '}';
  }
}
