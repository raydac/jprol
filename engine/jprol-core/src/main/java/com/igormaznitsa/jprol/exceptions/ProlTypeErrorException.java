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

/**
 * Type ProlTypeErrorException.
 */
public class ProlTypeErrorException extends ProlAbstractCatchableException {

  private static final Term TERM_ERROR = newAtom("type_error");

  /**
   * Type the term was required to have.
   */
  private final String validType;

  /**
   * Creates a new ProlTypeErrorException.
   *
   * @param validType the valid type
   * @param culprit   term that caused the error
   * @param cause     underlying failure
   */
  public ProlTypeErrorException(final String validType, final Term culprit, final Throwable cause) {
    super(culprit, cause);
    this.validType = validType == null ? UNDEFINED.getText() : validType;
  }

  /**
   * Creates a new ProlTypeErrorException.
   *
   * @param validType the valid type
   * @param message detail shown with the failure
   * @param culprit term that caused the error
   * @param cause underlying failure
   */
  public ProlTypeErrorException(final String validType, final String message, final Term culprit,
                                final Throwable cause) {
    super(message, culprit, cause, null);
    this.validType = validType == null ? UNDEFINED.getText() : validType;
  }

  /**
   * Creates a new ProlTypeErrorException.
   *
   * @param validType the valid type
   * @param message detail shown with the failure
   * @param culprit term that caused the error
   */
  public ProlTypeErrorException(final String validType, final String message, final Term culprit) {
    super(message, culprit);
    this.validType = validType == null ? UNDEFINED.getText() : validType;
  }

  /**
   * Creates a new ProlTypeErrorException.
   *
   * @param validType the valid type
   * @param culprit term that caused the error
   */
  public ProlTypeErrorException(final String validType, final Term culprit) {
    super(culprit);
    this.validType = validType == null ? UNDEFINED.getText() : validType;
  }

  /**
   * Get the valid type of this object.
   *
   * @return the valid type of this object
   */
  public String getValidType() {
    return validType;
  }


  @Override
  public Term getErrorTerm() {
    return TERM_ERROR;
  }

  @Override
  public TermStruct getAsStruct() {
    return this.makeErrorStruct(
        newStruct(TERM_ERROR, newAtom(this.validType), this.getCulprit()),
        this.getCulprit());
  }

}
