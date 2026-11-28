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
/*
 * Copyright (C) 2014 Igor Maznitsa (http://www.igormaznitsa.com)
 *
 * This program is free software: you can redistribute it and/or modify
 * it under the terms of the GNU General Public License as published by
 * the Free Software Foundation, either version 3 of the License, or
 * (at your option) any later version.
 *
 * This program is distributed in the hope that it will be useful,
 * but WITHOUT ANY WARRANTY; without even the implied warranty of
 * MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
 * GNU General Public License for more details.
 *
 * You should have received a copy of the GNU General Public License
 * along with this program.  If not, see <http://www.gnu.org/licenses/>.
 */

package com.igormaznitsa.jprol.data;

import static com.igormaznitsa.jprol.data.TermType.ATOM;
import static com.igormaznitsa.jprol.utils.ProlUtils.escapeSrc;
import static java.util.Objects.requireNonNull;

import com.igormaznitsa.jprol.exceptions.ProlTypeErrorException;
import com.igormaznitsa.jprol.logic.JProlContext;
import com.igormaznitsa.jprol.utils.lazy.LazyMap;
import java.util.Collections;
import java.util.Map;
import java.util.Optional;
import java.util.stream.Stream;

/**
 * A Prolog term. Atoms, numbers, variables, lists, and structures are terms.
 */
public class Term {

  private final String text;
  private final SourcePosition sourcePosition;

  Term(
      final String text,
      final SourcePosition sourcePosition
  ) {
    this.text = requireNonNull(text);
    this.sourcePosition = requireNonNull(sourcePosition);
  }

  /**
   * Check that the term is a null list term.
   *
   * @return true if it is a null list term, false otherwise
   * @since 3.0.0
   */
  public boolean isNullList() {
    return false;
  }

  /**
   * Check that the term is an anonymous variable.
   *
   * @return true if it is an anonymous variable, false otherwise
   * @since 3.0.0
   */
  public boolean isAnonymous() {
    return false;
  }

  /**
   * Find payload for specified context.
   *
   * @param context target context associated with payload
   * @param <T>     type of expected payload object
   * @return the payload object associated with the term in the context
   * @since 3.0.0
   */
  public <T> Optional<T> findPayload(final JProlContext context) {
    if (context == null) {
      return Optional.empty();
    }
    return context.findPayload(this);
  }

  /**
   * Stores an object on this term for one context and returns this term.
   *
   * @param context engine context for the call
   * @param value   stored value
   * @return the result
   */
  public Term setPayload(final JProlContext context, final Object value) {
    if (context != null) {
      context.setPayload(this, value);
    }
    return this;

  }

  /**
   * Make version of the term where a named variable replaced by a target term.
   *
   * @param varName    name of variable to be replaced, must not be null
   * @param targetTerm target term to be injected instead of the variable, must not be null
   * @return new version of the term with replaced variables or the same
   * @since 3.0.0
   */
  public Term replaceVar(final String varName, final Term targetTerm) {
    return this;
  }

  /**
   * Get source position for the term.
   *
   * @return the source position
   * @see SourcePosition#UNKNOWN
   */
  public SourcePosition getSourcePosition() {
    return this.sourcePosition;
  }

  /**
   * Operator precedence used when this term is printed, or zero when it is not an operator.
   *
   * @return the result
   */
  public int getPrecedence() {
    return 0;
  }

  /**
   * Characters of this term's name or numeric image.
   *
   * @return the result
   */
  public String getText() {
    return this.text;
  }

  /**
   * Kind of this term.
   *
   * @return the result
   */
  public TermType getTermType() {
    return ATOM;
  }

  /**
   * Named variables found inside this term, keyed by their name. The default is an empty map.
   *
   * @return the result
   */
  public Map<String, TermVar> findAllNamedVariables() {
    return Collections.emptyMap();
  }

  /**
   * Ground values of named variables found inside this term. The default is an empty map.
   *
   * @return the result
   */
  public Map<String, Term> findAllNamedVariableValues() {
    return Collections.emptyMap();
  }

  /**
   * Check that the term represents a ground term (not a variable)
   *
   * @return true if grounded term, false otherwise
   */
  public boolean isGround() {
    return true;
  }

  /**
   * Check that the term is non grounded.
   *
   * @return true if non grounded term, false otherwise
   */
  public boolean isUnground() {
    return false;
  }

  /**
   * Try to find ground value of the term it the term can contain internal values.
   *
   * @param <T> type ot expected term
   * @return a ground term if found as a value or the term, must not be null
   */
  @SuppressWarnings("unchecked")
  public <T extends Term> T tryGround() {
    return (T) this;
  }

  /**
   * Ground value of this term, or {@code defaultValue} when it is still unbound.
   *
   * @param <T> type parameter
   * @param defaultValue value returned when this term is unbound
   * @return the result
   */
  @SuppressWarnings("unchecked")
  public <T extends Term> T tryGroundOrDefault(final T defaultValue) {
    return (T) this;
  }

  /**
   * Stream for all (!) internal terms, in case of a list term it will stream even functor.
   * Do not use the method to iterate only children in compound terms. Use special methods in CompoundTerm
   *
   * @return stream of all terms
   * @see CompoundTerm#streamChildren()
   * @see CompoundTerm#spliteratorChildren()
   * @see CompoundTerm#iterator()
   */
  public Stream<Term> stream() {
    return Stream.of(this);
  }

  /**
   * Get stream of all non-anonymous variables in the term.
   *
   * @return stream contains all non-anonymous variables.
   */
  public Stream<TermVar> variables() {
    return Stream.empty();
  }

  /**
   * Text of this term as it would appear in consulted source.
   *
   * @return the result
   */
  public String toSrcString() {
    return '\'' + escapeSrc(getText()) + '\'';
  }

  @Override
  public String toString() {
    return this.toSrcString();
  }

  @Override
  public int hashCode() {
    return this.text.hashCode();
  }

  /**
   * Numeric value of this term.
   *
   * @return the result
   */
  public Number toNumber() {
    throw new ProlTypeErrorException("numeric", "NonNumeric term", this);
  }

  /**
   * Predicate indicator of this term, such as {@code foo/2}.
   *
   * @return the result
   */
  public String getSignature() {
    return this.getText() + "/0";
  }

  /**
   * Text written for this term by {@code write/1}.
   *
   * @return the result
   */
  public String forWrite() {
    return this.getText();
  }

  /**
   * Works like unify but don't change internal state of terms and can be used for check unify possibility.
   *
   * @param target target term to be checked, must not be null
   * @return true if it can be unified with the target term, false otherwise
   * @see #unifyWith(Term)
   */
  public boolean isUnifiableWith(Term target) {
    if (this == target) {
      return true;
    }

    final boolean result;
    switch (target.getTermType()) {
      case VAR: {
        target = ((TermVar) target).getValue();
        result = target == null || this.isUnifiableWith(target);
      }
      break;
      case OPERATOR:
      case ATOM: {
        result = this.getText().equals(target.getText());
      }
      break;
      case STRUCT: {
        final TermStruct thatStruct = (TermStruct) target;
        result = thatStruct.getArity() == 0 &&
            this.getText().equals(thatStruct.getFunctor().getText());
      }
      break;
      default:
        result = false;
        break;
    }
    return result;
  }

  /**
   * Unify the term with another term. It can change state if a non-ground variable.
   * We can say that this operation align state of terms.
   *
   * @param other term to be unified.
   * @return true if state aligned successfully, false otherwise.
   */
  public boolean unifyWith(final Term other) {
    if (this == other) {
      return true;
    }

    boolean result = false;

    switch (other.getTermType()) {
      case VAR: {
        final TermVar var = (TermVar) other;
        final Term value = var.getValue();
        if (value == null) {
          result = ((TermVar) other).setValue(this);
        } else {
          result = this.unifyWith(value);
        }
      }
      break;
      case OPERATOR:
      case ATOM: {
        result = this.getText().equals(other.getText());
      }
      break;
      case STRUCT: {
        final TermStruct thatStruct = (TermStruct) other;
        result = thatStruct.getArity() == 0 && getText().equals(thatStruct.getFunctor().getText());
      }
      break;
      default:
        break;
    }

    return result;
  }

  @Override
  public boolean equals(final Object obj) {
    if (this == obj) {
      return true;
    }
    if (!(obj instanceof Term)) {
      return false;
    }
    final Term that = (Term) obj;
    return (that instanceof TermOperator || that.isPlainAtom()) && this.text.equals(that.text);
  }

  final boolean isPlainAtom() {
    return this.getClass() == Term.class;
  }

  /**
   * Check that term can contain variables.
   *
   * @return true if the term can contain variables, false otherwise
   */
  public boolean canContainVariables() {
    return false;
  }

  /**
   * Arrange named variable values for their names.
   *
   * @param variables a mutable map as store for found variables.
   */
  protected void arrangeVariableValues(final Map<String, TermVar> variables) {
  }

  /**
   * Makes identically named variables in the two terms the same variable.
   *
   * @param termTwo other term whose named variables are aligned with this term
   */
  public final void arrangeVariablesWith(final Term termTwo) {
    if (this.canContainVariables() && termTwo.canContainVariables()) {
      final Map<String, TermVar> variables = new LazyMap<>();
      this.arrangeVariableValues(variables);
      termTwo.arrangeVariableValues(variables);
    }
  }

  /**
   * Number of characters in {@link #getText()}.
   *
   * @return the result
   */
  public int getTextLength() {
    return this.getText().length();
  }

  /**
   * Check that the term has a named variable among its content.
   *
   * @param name name of variable, must not be null
   * @return true if it contains, false otherwise
   */
  public boolean containsNamedVariable(final String name) {
    return false;
  }

  /**
   * Get cloned version of the term.
   *
   * @return a cloned version.
   */
  public Term makeClone() {
    return this;
  }

  /**
   * Get cloned version of the term, all named variables will be deduplicated.
   *
   * @param variables a mutable map to play a store for deduplication, must not be null
   * @return cloned term, must not be null
   */
  protected Term makeClone(final Map<TermVar, TermVar> variables) {
    return this;
  }

  /**
   * Get cloned version of term where grounded variables replaced by their values and non-grounded variables are aligned.
   *
   * @param variables a mutual map to be used as store for variables
   * @return cloned term, must not be null
   */
  public Term cloneAndReplaceVariables(final Map<TermVar, TermVar> variables) {
    return this;
  }

}
