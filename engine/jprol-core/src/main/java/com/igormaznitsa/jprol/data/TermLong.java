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

package com.igormaznitsa.jprol.data;

import static com.igormaznitsa.jprol.data.Terms.newDouble;
import static com.igormaznitsa.jprol.data.Terms.newLong;

import com.igormaznitsa.jprol.exceptions.ProlEvaluationErrorException;

/**
 * An integer Prolog number.
 */
public final class TermLong extends NumericTerm {

  private final long value;
  private Long boxedValue;

  TermLong(final String name, final SourcePosition sourcePosition) {
    this(Long.parseLong(name), sourcePosition);
  }

  TermLong(final long value, final SourcePosition sourcePosition) {
    super("", sourcePosition);
    this.value = value;
  }

  long longValue() {
    return this.value;
  }

  @Override
  public String toString() {
    final String val = this.getText();
    if (val.isEmpty()) {
      return Long.toString(this.value);
    } else {
      return val;
    }
  }

  @Override
  public int hashCode() {
    return Long.hashCode(this.value);
  }

  @Override
  public boolean equals(final Object obj) {
    if (obj == null) {
      return false;
    }
    if (obj == this) {
      return true;
    }

    if (obj.getClass() == TermLong.class) {
      final TermLong that = (TermLong) obj;
      return this.value == that.value;
    }

    return false;
  }

  @Override
  public Number toNumber() {
    Long cached = this.boxedValue;
    if (cached == null) {
      cached = this.value;
      this.boxedValue = cached;
    }
    return cached;
  }

  @Override
  public String toSrcString() {
    return Long.toString(this.value);
  }

  @Override
  public String getText() {
    return Long.toString(this.value);
  }

  @Override
  public int compare(final NumericTerm atom) {
    if (atom.isDouble()) {
      return Double.compare((double) this.value, ((TermDouble) atom).doubleValue());
    }
    return Long.compare(this.value, ((TermLong) atom).value);
  }

  @Override
  public NumericTerm add(final NumericTerm atom) {
    if (atom.isDouble()) {
      return newDouble((double) this.value + ((TermDouble) atom).doubleValue());
    }
    try {
      return newLong(Math.addExact(this.value, ((TermLong) atom).value));
    } catch (final ArithmeticException ex) {
      throw new ProlEvaluationErrorException("int_overflow", this);
    }
  }

  @Override
  public NumericTerm sub(final NumericTerm atom) {
    if (atom.isDouble()) {
      return newDouble((double) this.value - ((TermDouble) atom).doubleValue());
    }
    try {
      return newLong(Math.subtractExact(this.value, ((TermLong) atom).value));
    } catch (final ArithmeticException ex) {
      throw new ProlEvaluationErrorException("int_overflow", this);
    }
  }

  @Override
  public NumericTerm div(final NumericTerm atom) {
    if (atom.isDouble()) {
      return newDouble((double) this.value / ((TermDouble) atom).doubleValue());
    }
    final long divisor = ((TermLong) atom).value;
    if (this.value == Long.MIN_VALUE && divisor == -1L) {
      throw new ProlEvaluationErrorException("int_overflow", this);
    }
    return newLong(this.value / divisor);
  }

  @Override
  public NumericTerm mul(final NumericTerm atom) {
    if (atom.isDouble()) {
      return newDouble((double) this.value * ((TermDouble) atom).doubleValue());
    }
    try {
      return newLong(Math.multiplyExact(this.value, ((TermLong) atom).value));
    } catch (final ArithmeticException ex) {
      throw new ProlEvaluationErrorException("int_overflow", this);
    }
  }

  @Override
  public NumericTerm neg() {
    if (this.value == Long.MIN_VALUE) {
      throw new ProlEvaluationErrorException("int_overflow", this);
    }
    return newLong(-this.value);
  }

  @Override
  public boolean isDouble() {
    return false;
  }

  @Override
  public NumericTerm abs() {
    if (this.value >= 0L) {
      return this;
    }
    if (this.value == Long.MIN_VALUE) {
      throw new ProlEvaluationErrorException("int_overflow", this);
    }
    return newLong(-this.value);
  }

  @Override
  public NumericTerm sign() {
    long sign = 0L;
    if (this.value < 0L) {
      sign = -1L;
    } else if (this.value > 0L) {
      sign = 1L;
    }
    return newLong(sign);
  }
}
