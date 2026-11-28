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

package com.igormaznitsa.jprol.logic;

import static com.igormaznitsa.jprol.data.TermType.LIST;
import static com.igormaznitsa.jprol.data.TermType.VAR;
import static java.lang.System.identityHashCode;

import com.igormaznitsa.jprol.data.Term;
import com.igormaznitsa.jprol.data.TermList;
import com.igormaznitsa.jprol.data.TermStruct;
import com.igormaznitsa.jprol.data.TermVar;
import java.util.Arrays;
import java.util.IdentityHashMap;
import java.util.Map;

final class VariableStateSnapshot {

  private static final TermVar[] EMPTY_VARS = new TermVar[0];
  private static final VariableStateSnapshot EMPTY_SNAPSHOT =
      new VariableStateSnapshot(EMPTY_VARS, null);

  private final TermVar[] variables;
  private final Term[] sampleValues;

  private VariableStateSnapshot(final TermVar[] variables, final Term[] sampleValues) {
    this.variables = variables;
    this.sampleValues = sampleValues;
  }

  static VariableStateSnapshot ofRoot(
      final Term source,
      final Map<String, Term> predefinedValues
  ) {
    if (source == null || !source.canContainVariables()) {
      return null;
    }
    final Map<String, Term> predefined =
        predefinedValues == null || predefinedValues.isEmpty() ? null : predefinedValues;
    final Collector collector = new Collector(0, predefined != null);
    extractAllVariables(collector, source, predefined);
    return collector.toRootSnapshot();
  }

  static VariableStateSnapshot ofSubgoalTerms(
      final Term rootGoal,
      final Term currentGoal,
      final Term nextAndGoal
  ) {
    final boolean rootMayHoldVars = rootGoal != null && rootGoal.canContainVariables();
    final boolean currentMayHoldVars =
        currentGoal != null && currentGoal != rootGoal && currentGoal.canContainVariables();
    final boolean nextMayHoldVars = nextAndGoal != null && nextAndGoal.canContainVariables();
    if (!rootMayHoldVars && !currentMayHoldVars && !nextMayHoldVars) {
      return EMPTY_SNAPSHOT;
    }

    final Collector collector = new Collector(0, false);
    if (rootMayHoldVars) {
      extractAllVariables(collector, rootGoal, null);
    }
    if (currentMayHoldVars) {
      extractAllVariables(collector, currentGoal, null);
    }
    if (nextMayHoldVars) {
      extractAllVariables(collector, nextAndGoal, null);
    }
    return collector.toSubgoalSnapshot();
  }

  private static void extractAllVariables(
      final Collector collector,
      final Term src,
      final Map<String, Term> predefinedValues
  ) {
    Term current = src;
    while (current != null) {
      final Term next;
      switch (current.getTermType()) {
        case LIST:
          next = extractFromList(collector, (TermList) current, predefinedValues);
          break;
        case STRUCT:
          next = extractFromStruct(collector, (TermStruct) current, predefinedValues);
          break;
        case VAR: {
          final TermVar var = (TermVar) current;
          if (!collector.markVisited(var)) {
            return;
          }
          final Term immediate = var.getImmediateValue();
          if (predefinedValues != null) {
            final Term predefined = predefinedValues.get(var.getText());
            if (predefined != null) {
              collector.recordWithSample(var, predefined);
              if (predefined.canContainVariables()) {
                extractAllVariables(collector, predefined, null);
              }
            } else if (immediate == null) {
              collector.recordWithSample(var, null);
            }
          } else if (immediate == null) {
            collector.recordUnbound(var);
          }
          next = immediate;
          break;
        }
        default:
          return;
      }
      current = next;
    }
  }

  private static Term extractFromList(
      final Collector collector,
      final TermList startList,
      final Map<String, Term> predefinedValues
  ) {
    TermList list = startList;
    while (!list.isNullList()) {
      final Term head = list.getHead();
      if (head.canContainVariables()) {
        extractAllVariables(collector, head, predefinedValues);
      }
      final Term tail = list.getTail();
      if (tail.getTermType() != LIST) {
        return tail;
      }
      list = (TermList) tail;
    }
    return null;
  }

  private static Term extractFromStruct(
      final Collector collector,
      final TermStruct struct,
      final Map<String, Term> predefinedValues
  ) {
    final int arity = struct.getArity();
    if (arity == 0) {
      return null;
    }
    for (int i = 0; i < arity - 1; i++) {
      final Term arg = struct.getArgumentAt(i);
      if (arg.canContainVariables()) {
        extractAllVariables(collector, arg, predefinedValues);
      }
    }
    return struct.getArgumentAt(arity - 1);
  }

  boolean hasPredefinedValues() {
    return this.sampleValues != null;
  }

  VariableStateSnapshot snapshotCurrentState() {
    final TermVar[] source = this.variables;
    if (source.length == 0) {
      return this;
    }
    if (this.sampleValues != null) {
      return this.snapshotFromPredefined(source);
    }

    int changedCount = 0;
    boolean mayIntroduceVariables = false;
    for (final TermVar variable : source) {
      final Term immediate = variable.getImmediateValue();
      if (immediate != null) {
        changedCount++;
        if (immediate.canContainVariables()) {
          mayIntroduceVariables = true;
        }
      }
    }
    if (changedCount == 0) {
      return this;
    }

    if (!mayIntroduceVariables) {
      final int remaining = source.length - changedCount;
      if (remaining == 0) {
        return EMPTY_SNAPSHOT;
      }
      final TermVar[] shrunk = new TermVar[remaining];
      int out = 0;
      for (final TermVar variable : source) {
        if (variable.getImmediateValue() == null) {
          shrunk[out++] = variable;
        }
      }
      return new VariableStateSnapshot(shrunk, null);
    }

    final Collector collector = new Collector(source.length, false);
    for (final TermVar variable : source) {
      if (variable.getImmediateValue() == null && collector.markVisited(variable)) {
        collector.recordUnbound(variable);
      }
    }
    for (final TermVar variable : source) {
      final Term immediate = variable.getImmediateValue();
      if (immediate != null && immediate.canContainVariables()) {
        collector.markVisited(variable);
        extractAllVariables(collector, immediate, null);
      }
    }
    return collector.toSubgoalSnapshot();
  }

  private VariableStateSnapshot snapshotFromPredefined(final TermVar[] source) {
    final Collector collector = new Collector(source.length, false);
    for (final TermVar variable : source) {
      final Term immediate = variable.getImmediateValue();
      if (immediate == null) {
        if (collector.markVisited(variable)) {
          collector.recordUnbound(variable);
        }
      } else if (immediate.canContainVariables()) {
        collector.markVisited(variable);
        extractAllVariables(collector, immediate, null);
      }
    }
    return collector.toSubgoalSnapshot();
  }

  void resetToState() {
    final TermVar[] vars = this.variables;
    final Term[] samples = this.sampleValues;
    if (samples == null) {
      for (final TermVar variable : vars) {
        if (variable.getImmediateValue() != null) {
          variable.setImmediateValue(null);
        }
      }
    } else {
      for (int i = 0; i < vars.length; i++) {
        final TermVar variable = vars[i];
        final Term expected = samples[i];
        if (variable.getImmediateValue() != expected) {
          variable.setImmediateValue(expected);
        }
      }
    }
  }

  @Override
  public String toString() {
    final StringBuilder buffer = new StringBuilder();
    buffer.append(super.toString()).append('[');
    for (int i = 0; i < this.variables.length; i++) {
      if (i > 0) {
        buffer.append(',');
      }
      final TermVar value = this.variables[i];
      final String valueTxt;
      if (value == null) {
        valueTxt = ".NULL";
      } else if (value.getTermType() == VAR) {
        valueTxt = value.isGround()
            ? value.toSrcString() + '{' + identityHashCode(value) + "}[" + value.getValue() + ']'
            : value.toSrcString() + '{' + identityHashCode(value) + '}';
      } else {
        valueTxt = value.forWrite();
      }
      buffer.append(value == null ? valueTxt : value.toSrcString())
          .append('{')
          .append(value == null ? "<NULL>" : identityHashCode(value))
          .append("}=")
          .append(valueTxt);
    }
    buffer.append(']');
    return buffer.toString();
  }

  private static final class Collector {

    private static final int LINEAR_VISITED_LIMIT = 16;
    private static final int INITIAL_COLLECTED_CAPACITY = 8;

    private final TermVar[] linearVisited;
    private int visitedCount;
    private IdentityHashMap<TermVar, Boolean> overflowVisited;

    private TermVar[] collectedVars;
    private Term[] collectedSamples;
    private int collectedCount;
    private boolean hasNonNullSample;

    Collector(final int expectedSize, final boolean withSamples) {
      if (expectedSize > LINEAR_VISITED_LIMIT) {
        this.linearVisited = null;
        this.overflowVisited = new IdentityHashMap<>(expectedSize * 2);
      } else {
        this.linearVisited = new TermVar[LINEAR_VISITED_LIMIT];
      }
      if (withSamples) {
        final int cap = Math.max(INITIAL_COLLECTED_CAPACITY, expectedSize);
        this.collectedVars = new TermVar[cap];
        this.collectedSamples = new Term[cap];
      }
    }

    boolean markVisited(final TermVar variable) {
      if (this.overflowVisited != null) {
        return this.overflowVisited.put(variable, Boolean.TRUE) == null;
      }
      for (int i = 0; i < this.visitedCount; i++) {
        if (this.linearVisited[i] == variable) {
          return false;
        }
      }
      if (this.visitedCount == LINEAR_VISITED_LIMIT) {
        final IdentityHashMap<TermVar, Boolean> promoted =
            new IdentityHashMap<>(LINEAR_VISITED_LIMIT * 2);
        for (int i = 0; i < this.visitedCount; i++) {
          promoted.put(this.linearVisited[i], Boolean.TRUE);
        }
        this.overflowVisited = promoted;
        return promoted.put(variable, Boolean.TRUE) == null;
      }
      this.linearVisited[this.visitedCount++] = variable;
      return true;
    }

    void recordUnbound(final TermVar variable) {
      if (this.collectedVars == null) {
        this.collectedVars = new TermVar[INITIAL_COLLECTED_CAPACITY];
      } else if (this.collectedCount == this.collectedVars.length) {
        this.collectedVars = Arrays.copyOf(this.collectedVars, this.collectedVars.length << 1);
      }
      this.collectedVars[this.collectedCount++] = variable;
    }

    void recordWithSample(final TermVar variable, final Term sample) {
      if (this.collectedCount == this.collectedVars.length) {
        final int grown = this.collectedVars.length << 1;
        this.collectedVars = Arrays.copyOf(this.collectedVars, grown);
        this.collectedSamples = Arrays.copyOf(this.collectedSamples, grown);
      }
      this.collectedVars[this.collectedCount] = variable;
      this.collectedSamples[this.collectedCount] = sample;
      this.collectedCount++;
      if (sample != null) {
        this.hasNonNullSample = true;
      }
    }

    VariableStateSnapshot toRootSnapshot() {
      if (this.collectedCount == 0) {
        return null;
      }
      final TermVar[] vars = this.collectedCount == this.collectedVars.length
          ? this.collectedVars
          : Arrays.copyOf(this.collectedVars, this.collectedCount);
      final Term[] samples = this.hasNonNullSample
          ? (this.collectedCount == this.collectedSamples.length
          ? this.collectedSamples
          : Arrays.copyOf(this.collectedSamples, this.collectedCount))
          : null;
      return new VariableStateSnapshot(vars, samples);
    }

    VariableStateSnapshot toSubgoalSnapshot() {
      if (this.collectedCount == 0) {
        return EMPTY_SNAPSHOT;
      }
      final TermVar[] vars = this.collectedCount == this.collectedVars.length
          ? this.collectedVars
          : Arrays.copyOf(this.collectedVars, this.collectedCount);
      return new VariableStateSnapshot(vars, null);
    }
  }
}
