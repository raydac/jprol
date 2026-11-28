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

import com.igormaznitsa.jprol.data.Term;
import com.igormaznitsa.jprol.data.TermStruct;
import java.util.Locale;

/**
 * Type ProlEvaluationErrorException.
 */
public class ProlEvaluationErrorException extends ProlAbstractCatchableException {

  private static final Term TERM_ERROR = newAtom("evaluation_error");

  /**
   * Arithmetic error that was raised.
   */
  private final String error;

  /**
   * Creates a new ProlEvaluationErrorException.
   *
   * @param error   formal part of the error ball
   * @param culprit term that caused the error
   * @param cause   underlying failure
   */
  public ProlEvaluationErrorException(final String error, final Term culprit,
                                      final Throwable cause) {
    super(culprit, cause);
    this.error = error == null ? UNDEFINED.getText() : error;
  }

  /**
   * Creates a new ProlEvaluationErrorException.
   *
   * @param error formal part of the error ball
   * @param message detail shown with the failure
   * @param culprit term that caused the error
   * @param cause underlying failure
   */
  public ProlEvaluationErrorException(final String error, final String message, final Term culprit,
                                      final Throwable cause) {
    super(message, culprit, cause, null);
    this.error = error == null ? UNDEFINED.getText() : error;
  }

  /**
   * Creates a new ProlEvaluationErrorException.
   *
   * @param error formal part of the error ball
   * @param message detail shown with the failure
   * @param culprit term that caused the error
   */
  public ProlEvaluationErrorException(final String error, final String message,
                                      final Term culprit) {
    super(message, culprit);
    this.error = error == null ? UNDEFINED.getText() : error;
  }

  /**
   * Creates a new ProlEvaluationErrorException.
   *
   * @param error formal part of the error ball
   * @param culprit term that caused the error
   */
  public ProlEvaluationErrorException(final String error, final Term culprit) {
    super(culprit);
    this.error = error;
  }

  /**
   * Get the error of this object.
   *
   * @return the error of this object
   */
  public String getError() {
    return this.error;
  }


  @Override
  public Term getErrorTerm() {
    return TERM_ERROR;
  }

  @Override
  public TermStruct getAsStruct() {
    return this.makeErrorStruct(
        newStruct(TERM_ERROR, newAtom(this.error.replace(' ', '_').toLowerCase(Locale.ROOT))),
        this.getCulprit());
  }
}
