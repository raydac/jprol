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

import com.igormaznitsa.jprol.data.SourcePosition;

/**
 * Strong version of abort, it will stop work of root context.
 *
 * @since 3.0.0
 */
public class ProlHaltExecutionException extends ProlAbortExecutionException {
  /**
   * Creates a new ProlHaltExecutionException.
   */
  public ProlHaltExecutionException() {
    super("Halted", 0L, null);
  }

  /**
   * Creates a new ProlHaltExecutionException.
   *
   * @param status status code passed to abort or halt
   */
  public ProlHaltExecutionException(long status) {
    super("Halted", status, null);
  }

  /**
   * Creates a new ProlHaltExecutionException.
   *
   * @param cause          underlying failure
   * @param status         status code passed to abort or halt
   * @param sourcePosition source position stored on the created term
   */
  public ProlHaltExecutionException(final String cause, final long status,
                                    final SourcePosition sourcePosition) {
    super(cause, status, sourcePosition);
  }
}
