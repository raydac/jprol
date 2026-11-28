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

/**
 * Type ProlDomainErrorException.
 */
public class ProlDomainErrorException extends ProlAbstractCatchableException {

  private static final Term ERROR_TERM = newAtom("domain_error");

  /**
   * Domain the term was required to belong to.
   */
  private final String validDomain;

  /**
   * Creates a new ProlDomainErrorException.
   *
   * @param message        detail shown with the failure
   * @param culprit        term that caused the error
   * @param cause          underlying failure
   * @param sourcePosition source position stored on the created term
   * @param validDomain    the valid domain
   */
  public ProlDomainErrorException(
      final String message,
      final Term culprit,
      final Throwable cause,
      final SourcePosition sourcePosition,
      final String validDomain
  ) {
    super(message, culprit, cause, sourcePosition);
    this.validDomain = validDomain == null ? UNDEFINED.getText() : validDomain;
  }

  /**
   * Creates a new ProlDomainErrorException.
   *
   * @param validDomain the valid domain
   * @param culprit term that caused the error
   * @param cause underlying failure
   */
  public ProlDomainErrorException(
      final String validDomain,
      final Term culprit,
      final Throwable cause
  ) {
    this(null, culprit, cause, null, validDomain);
  }

  /**
   * Creates a new ProlDomainErrorException.
   *
   * @param validDomain the valid domain
   * @param message detail shown with the failure
   * @param culprit term that caused the error
   * @param cause underlying failure
   */
  public ProlDomainErrorException(
      final String validDomain,
      final String message,
      final Term culprit,
      final Throwable cause) {
    this(message, culprit, cause, null, validDomain);
  }

  /**
   * Creates a new ProlDomainErrorException.
   *
   * @param validDomain the valid domain
   * @param message detail shown with the failure
   * @param culprit term that caused the error
   */
  public ProlDomainErrorException(final String validDomain, final String message,
                                  final Term culprit) {
    this(message, culprit, null, null, validDomain);
  }

  /**
   * Creates a new ProlDomainErrorException.
   *
   * @param validDomain the valid domain
   * @param culprit term that caused the error
   */
  public ProlDomainErrorException(final String validDomain, final Term culprit) {
    this(null, culprit, null, null, validDomain);
  }

  @Override
  public String getMessage() {
    return String.format("%s: detected = %s, expected = %s",
        (super.getMessage() == null ? "domain_error" : super.getMessage()),
        this.getCulprit().getText(), (this.validDomain == null ? "not defined" : this.validDomain));
  }

  /**
   * Get the valid domain of this object.
   *
   * @return the valid domain of this object
   */
  public String getValidDomain() {
    return this.validDomain;
  }

  @Override
  public Term getErrorTerm() {
    return ERROR_TERM;
  }

  @Override
  public TermStruct getAsStruct() {
    return this.makeErrorStruct(
        newStruct(ERROR_TERM, newAtom(this.validDomain), this.getCulprit()),
        this.getCulprit());
  }
}
