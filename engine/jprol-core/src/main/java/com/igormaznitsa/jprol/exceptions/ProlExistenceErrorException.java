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
 * Type ProlExistenceErrorException.
 */
public class ProlExistenceErrorException extends ProlAbstractCatchableException {

  private static final Term ERROR_TERM = newAtom("existence_error");

  /**
   * Kind of object that was required to exist.
   */
  private final String objectType;

  /**
   * Creates a new ProlExistenceErrorException.
   *
   * @param objectType the object type
   * @param culprit    term that caused the error
   * @param cause      underlying failure
   */
  public ProlExistenceErrorException(final String objectType, final Term culprit,
                                     final Throwable cause) {
    super(culprit, cause);
    this.objectType = objectType == null ? UNDEFINED.getText() : objectType;
  }

  /**
   * Creates a new ProlExistenceErrorException.
   *
   * @param objectType the object type
   * @param message detail shown with the failure
   * @param culprit term that caused the error
   * @param cause underlying failure
   */
  public ProlExistenceErrorException(final String objectType, final String message,
                                     final Term culprit, final Throwable cause) {
    super(message, culprit, cause, null);
    this.objectType = objectType == null ? UNDEFINED.getText() : objectType;
  }

  /**
   * Creates a new ProlExistenceErrorException.
   *
   * @param objectType the object type
   * @param message detail shown with the failure
   * @param culprit term that caused the error
   */
  public ProlExistenceErrorException(final String objectType, final String message,
                                     final Term culprit) {
    super(message, culprit);
    this.objectType = objectType == null ? UNDEFINED.getText() : objectType;
  }

  /**
   * Creates a new ProlExistenceErrorException.
   *
   * @param objectType the object type
   * @param culprit term that caused the error
   */
  public ProlExistenceErrorException(final String objectType, final Term culprit) {
    super(culprit);
    this.objectType = objectType == null ? UNDEFINED.getText() : objectType;
  }

  @Override
  public Term getErrorTerm() {
    return ERROR_TERM;
  }

  @Override
  public TermStruct getAsStruct() {
    return this.makeErrorStruct(
        newStruct(ERROR_TERM, newAtom(this.objectType), this.getCulprit()),
        this.getCulprit());
  }

}
