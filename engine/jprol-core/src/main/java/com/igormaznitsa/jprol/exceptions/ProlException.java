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

/**
 * Unchecked failure raised by the engine.
 */
public class ProlException extends RuntimeException {

  /**
   * Creates a new ProlException.
   *
   * @param cause underlying failure
   */
  public ProlException(final Throwable cause) {
    super(cause);
  }

  /**
   * Creates a new ProlException.
   *
   * @param message detail shown with the failure
   * @param cause   underlying failure
   */
  public ProlException(final String message, final Throwable cause) {
    super(message, cause);
  }

  /**
   * Creates a new ProlException.
   *
   * @param message detail shown with the failure
   */
  public ProlException(final String message) {
    super(message);
  }

  /**
   * Creates a new ProlException.
   */
  public ProlException() {
    super();
  }

  @Override
  public String getMessage() {
    final String message = super.getMessage();
    if (message == null) {
      return this.getClass().getCanonicalName();
    } else {
      return message;
    }
  }

}
