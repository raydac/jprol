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

import com.igormaznitsa.jprol.data.Term;
import com.igormaznitsa.jprol.data.TermStruct;
import java.util.IdentityHashMap;

/**
 * Prolog error whose formal term was supplied by caller code.
 */
public final class ProlCustomErrorException extends ProlAbstractCatchableException {

  /**
   * Formal term of this error.
   */
  private final Term error;
  /**
   * Ball term presented to catch/3.
   */
  private final Term ball;

  /**
   * Creates a catchable error with the given formal term and culprit.
   *
   * @param error   formal part of the error ball
   * @param culprit term that caused the error
   */
  public ProlCustomErrorException(final Term error, final Term culprit) {
    super(culprit);
    if (error == null) {
      throw new IllegalArgumentException("Error must not be null");
    }
    this.error = error;
    this.ball = error.cloneAndReplaceVariables(new IdentityHashMap<>());
  }

  @Override
  public Term getErrorTerm() {
    return this.error;
  }

  @Override
  public Term getBall() {
    return this.ball;
  }

  @Override
  public TermStruct getAsStruct() {
    return this.makeErrorStruct(this.error, this.getCulprit());
  }

}
