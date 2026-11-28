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

import com.igormaznitsa.jprol.data.Term;
import com.igormaznitsa.jprol.data.TermStruct;

/**
 * ISO {@code instantiation_error}: a term is still a variable where a value is required.
 */
public class ProlInstantiationErrorException extends ProlAbstractCatchableException {

  private static final Term TERM_ERROR = newAtom("instantiation_error");

  /**
   * Creates a new ProlInstantiationErrorException.
   *
   * @param culprit term that caused the error
   * @param cause   underlying failure
   */
  public ProlInstantiationErrorException(final Term culprit, final Throwable cause) {
    super(culprit, cause);
  }

  /**
   * Creates a new ProlInstantiationErrorException.
   *
   * @param message detail shown with the failure
   * @param culprit term that caused the error
   * @param cause underlying failure
   */
  public ProlInstantiationErrorException(final String message, final Term culprit,
                                         final Throwable cause) {
    super(message, culprit, cause, null);
  }

  /**
   * Creates a new ProlInstantiationErrorException.
   *
   * @param message detail shown with the failure
   * @param culprit term that caused the error
   */
  public ProlInstantiationErrorException(final String message, final Term culprit) {
    super(message, culprit);
  }

  /**
   * Creates a new ProlInstantiationErrorException.
   *
   * @param culprit term that caused the error
   */
  public ProlInstantiationErrorException(final Term culprit) {
    super(culprit);
  }


  @Override
  public Term getErrorTerm() {
    return TERM_ERROR;
  }

  @Override
  public TermStruct getAsStruct() {
    return this.makeErrorStruct(TERM_ERROR, this.getCulprit());
  }
}
