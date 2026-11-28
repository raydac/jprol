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
 * Type ProlPermissionErrorException.
 */
public class ProlPermissionErrorException extends ProlAbstractCatchableException {

  private static final Term TERM_ERROR = newAtom("permission_error");
  /**
   * Operation that was refused.
   */
  private final String operation;

  /**
   * Permission that was refused.
   */
  private final String permissionType;

  /**
   * Creates a new ProlPermissionErrorException.
   *
   * @param operation      the operation
   * @param permissionType the permission type
   * @param culprit        term that caused the error
   * @param cause          underlying failure
   */
  public ProlPermissionErrorException(final String operation, final String permissionType,
                                      final Term culprit, final Throwable cause) {
    super(culprit, cause);
    this.operation = operation == null ? UNDEFINED.getText() : operation;
    this.permissionType = permissionType == null ? UNDEFINED.getText() : permissionType;
  }

  /**
   * Creates a new ProlPermissionErrorException.
   *
   * @param operation the operation
   * @param permissionType the permission type
   * @param message detail shown with the failure
   * @param culprit term that caused the error
   * @param cause underlying failure
   */
  public ProlPermissionErrorException(final String operation, final String permissionType,
                                      final String message, final Term culprit,
                                      final Throwable cause) {
    super(message, culprit, cause, null);
    this.operation = operation == null ? UNDEFINED.getText() : operation;
    this.permissionType = permissionType == null ? UNDEFINED.getText() : permissionType;
  }

  /**
   * Creates a new ProlPermissionErrorException.
   *
   * @param operation the operation
   * @param permissionType the permission type
   * @param message detail shown with the failure
   * @param culprit term that caused the error
   */
  public ProlPermissionErrorException(final String operation, final String permissionType,
                                      final String message, final Term culprit) {
    super(message, culprit);
    this.operation = operation == null ? UNDEFINED.getText() : operation;
    this.permissionType = permissionType == null ? UNDEFINED.getText() : permissionType;
  }

  /**
   * Creates a new ProlPermissionErrorException.
   *
   * @param operation the operation
   * @param permissionType the permission type
   * @param culprit term that caused the error
   */
  public ProlPermissionErrorException(final String operation, final String permissionType,
                                      final Term culprit) {
    super(culprit);
    this.operation = operation == null ? UNDEFINED.getText() : operation;
    this.permissionType = permissionType == null ? UNDEFINED.getText() : permissionType;
  }

  /**
   * Get the operation of this object.
   *
   * @return the operation of this object
   */
  public String getOperation() {
    return operation;
  }

  /**
   * Get the permission type of this object.
   *
   * @return the permission type of this object
   */
  public String getPermissionType() {
    return permissionType;
  }

  @Override
  public Term getErrorTerm() {
    return TERM_ERROR;
  }

  @Override
  public TermStruct getAsStruct() {
    return this.makeErrorStruct(
        newStruct(TERM_ERROR, newAtom(this.operation), newAtom(this.permissionType),
            this.getCulprit()),
        this.getCulprit());
  }

}
