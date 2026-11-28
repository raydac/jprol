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

import static com.igormaznitsa.jprol.data.TermType.ATOM;
import static com.igormaznitsa.jprol.data.TermType.OPERATOR;
import static com.igormaznitsa.jprol.data.TermType.STRUCT;
import static com.igormaznitsa.jprol.data.TermType.VAR;
import static com.igormaznitsa.jprol.data.Terms.newStruct;
import static com.igormaznitsa.jprol.trace.TraceEvent.CALL;
import static com.igormaznitsa.jprol.trace.TraceEvent.EXIT;
import static com.igormaznitsa.jprol.trace.TraceEvent.FAIL;
import static com.igormaznitsa.jprol.trace.TraceEvent.REDO;
import static java.lang.System.identityHashCode;
import static java.util.Objects.requireNonNull;
import static java.util.stream.Collectors.joining;
import static java.util.stream.Collectors.toMap;

import com.igormaznitsa.jprol.data.CompoundTerm;
import com.igormaznitsa.jprol.data.NumericTerm;
import com.igormaznitsa.jprol.data.SourcePosition;
import com.igormaznitsa.jprol.data.Term;
import com.igormaznitsa.jprol.data.TermStruct;
import com.igormaznitsa.jprol.data.TermType;
import com.igormaznitsa.jprol.data.TermVar;
import com.igormaznitsa.jprol.exceptions.ProlChoicePointInterruptedException;
import com.igormaznitsa.jprol.exceptions.ProlChoicePointStackOverflowException;
import com.igormaznitsa.jprol.exceptions.ProlCriticalError;
import com.igormaznitsa.jprol.exceptions.ProlHaltExecutionException;
import com.igormaznitsa.jprol.kbase.IteratorType;
import com.igormaznitsa.jprol.trace.TraceEvent;
import com.igormaznitsa.jprol.utils.ProlAssertions;
import java.util.Collections;
import java.util.Comparator;
import java.util.HashMap;
import java.util.Iterator;
import java.util.Map;
import java.util.Optional;
import java.util.function.BiConsumer;

/**
 * One goal on the prove stack, together with the bindings and alternatives of that attempt.
 */
public final class JProlChoicePoint implements Comparator<Term> {

  private static final BiConsumer<String, Term> NULL_UNDEFINED_PREDICATE_CONSUMER =
      (signature, term) -> {
      };

  private static final int CP_SUCCESS = 0;
  private static final int CP_FAIL = 1;
  private static final int CP_STACK_CHANGED = 2;
  private static final int CP_PUSH_SUBGOAL = 3;
  private static final int CP_TAIL_CALL = 4;
  private static final int NOT_CONTROL = -1;

  private static final int RS_PUSH_SUBGOAL = 0;
  private static final int RS_SUCCESS = 1;
  private static final int RS_FAIL = 2;
  private static final int RS_TAIL_CALL = 3;

  private static final int FLAG_VERIFY = 1;
  private static final int FLAG_TRACE = 1 << 1;
  private static final int FLAG_SNAPSHOT_INITIALIZED = 1 << 2;
  private static final int FLAG_HAS_ALTERNATIVES = 1 << 3;
  private static final int FLAG_NEEDS_SNAPSHOT_RESET = 1 << 4;
  private static final int FLAG_CUT_ACTIVATED = 1 << 5;
  private static final int FLAG_PROPAGATES_CUT = 1 << 6;
  private static final int FLAG_FIRST_RESOLVE_CALL = 1 << 7;
  private static final int FLAG_PROVE_STACK_IN_USE = 1 << 8;
  private static final int MASK_ACTIVE_CALLER_CUT = FLAG_CUT_ACTIVATED | FLAG_PROPAGATES_CUT;

  private final JProlContext context;
  private final JProlChoicePoint rootChoicePoint;
  private final Object associatedObject;

  private int flags;
  private Term rootGroundedGoal;
  private Term goalTerm;
  private VariableStateSnapshot varSnapshot;
  private Map<String, TermVar> variables;
  private ProveStack reusableProveStack;
  private Object internalAuxiliaryObject;
  private JProlChoicePoint prevCp;
  private JProlChoicePoint parentCp;
  private JProlChoicePoint nextCp;
  private Term childConnectingTerm;
  private Term thisConnector;
  private Term nextAndTerm;
  private Term nextAndTermForNextGoal;
  private Iterator<TermStruct> clauseIterator;

  private JProlChoicePoint(
      final JProlContext context,
      final Term goal,
      final Map<String, Term> variableMap,
      final Object associatedObject,
      final JProlChoicePoint rootChoicePoint,
      final boolean trace,
      final boolean verify,
      final Object internalAuxiliaryObject,
      final boolean internalSubGoal
  ) {
    this.internalAuxiliaryObject = internalAuxiliaryObject;
    this.associatedObject = associatedObject;
    this.rootChoicePoint = rootChoicePoint == null ? this : rootChoicePoint;
    final TermType rawGoalType = goal.getTermType();
    this.goalTerm = rawGoalType == ATOM ? newStruct(goal) : goal;
    this.context = context;

    int initialFlags = FLAG_HAS_ALTERNATIVES | FLAG_PROPAGATES_CUT | FLAG_FIRST_RESOLVE_CALL;
    if (verify) {
      initialFlags |= FLAG_VERIFY;
    }
    if (trace) {
      initialFlags |= FLAG_TRACE;
    }

    final Term grounded = rawGoalType == STRUCT ? goal : goal.tryGround();
    if (verify && grounded.getTermType() != STRUCT) {
      ProlAssertions.assertCallable(grounded);
    }

    if (rootChoicePoint == null) {
      this.rootGroundedGoal = grounded.getTermType() == ATOM ? null : grounded;
      if (internalSubGoal) {
        this.varSnapshot = null;
        if (grounded.getTermType() == ATOM) {
          initialFlags |= FLAG_SNAPSHOT_INITIALIZED;
        }
      } else {
        this.varSnapshot = grounded.getTermType() == ATOM
            ? null
            : VariableStateSnapshot.ofRoot(grounded, variableMap);
        initialFlags |= FLAG_SNAPSHOT_INITIALIZED;
        if (this.varSnapshot != null && this.varSnapshot.hasPredefinedValues()) {
          initialFlags |= FLAG_NEEDS_SNAPSHOT_RESET;
        }
      }
      this.parentCp = this;
      this.prevCp = null;
    } else {
      this.rootGroundedGoal = null;
      this.varSnapshot = null;
      if (grounded.getTermType() == ATOM) {
        initialFlags |= FLAG_SNAPSHOT_INITIALIZED;
      }
      this.prevCp = rootChoicePoint.parentCp;
      rootChoicePoint.parentCp = this;
    }
    this.flags = initialFlags;
  }

  JProlChoicePoint(
      final JProlContext context,
      final Term goal,
      final Map<String, Term> variableMap,
      final Object associatedObject
  ) {
    this(
        context,
        goal,
        variableMap,
        associatedObject,
        null,
        context.isTrace(),
        context.isVerify(),
        null,
        false
    );
  }

  static boolean executeIfThenFast(final JProlChoicePoint goal, final TermStruct predicate) {
    final Term rawCondition = predicate.getArgumentAt(0);
    if (!goal.isTrace() && !goal.context.isTrace()) {
      final Term groundedCondition = rawCondition.tryGround();
      if (groundedCondition.getTermType() == STRUCT) {
        final TermStruct condStruct = (TermStruct) groundedCondition;
        final PredicateInvoker invoker = goal.findProcessorInLibraries(condStruct);
        if (invoker.isPureDeterministicTest()) {
          if (invoker.execute(goal, condStruct)) {
            final JProlChoicePoint thenPart =
                goal.replaceLastGoalAtChain(predicate.getArgumentAt(1));
            goal.retainChoicesOutsideIfThen(thenPart);
            return true;
          }
          goal.resetLogicalAlternativesFlag();
          return false;
        }
      }
    }

    final JProlChoicePoint leftSubbranch =
        goal.context.makeChoicePoint(rawCondition, goal.associatedObject);
    if (leftSubbranch.prove() != null) {
      final JProlChoicePoint thenPart = goal.replaceLastGoalAtChain(predicate.getArgumentAt(1));
      goal.retainChoicesOutsideIfThen(thenPart);
      return true;
    }
    goal.resetLogicalAlternativesFlag();
    return false;
  }

  private static void traceCallOrRedo(final JProlChoicePoint goal) {
    if (isTraceControlConnective(goal.goalTerm)) {
      return;
    }
    final boolean isFirst = (goal.flags & FLAG_FIRST_RESOLVE_CALL) != 0;
    goal.flags &= ~FLAG_FIRST_RESOLVE_CALL;
    final TraceEvent event = isFirst ? CALL : REDO;
    goal.context.fireTraceEvent(event, goal);
  }

  private static void traceExit(final JProlChoicePoint goal) {
    if (isTraceControlConnective(goal.goalTerm)) {
      return;
    }
    goal.context.fireTraceEvent(EXIT, goal);
  }

  private static void traceFail(final JProlChoicePoint goal) {
    if (isTraceControlConnective(goal.goalTerm)) {
      return;
    }
    goal.context.fireTraceEvent(FAIL, goal);
  }

  private static boolean isTraceControlConnective(final Term term) {
    if (term.getTermType() != STRUCT) {
      return false;
    }
    final TermStruct struct = (TermStruct) term;
    if (struct.getArity() != 2) {
      return false;
    }
    final String name = struct.getFunctor().getText();
    return name.length() == 1 && (name.charAt(0) == ',' || name.charAt(0) == ';');
  }

  private static boolean isConjunctionStruct(final Term term) {
    if (term.getTermType() != STRUCT) {
      return false;
    }
    final TermStruct struct = (TermStruct) term;
    if (struct.getArity() != 2) {
      return false;
    }
    final String name = struct.getFunctor().getText();
    return name.length() == 1 && name.charAt(0) == ',';
  }

  private static void propagateCutAndTryCollapseParent(
      final ProveStack proveStack,
      final JProlChoicePoint activeSelf,
      final JProlChoicePoint root,
      final int cpResult
  ) {
    final int stackSize = proveStack.size();
    if (stackSize < 2) {
      return;
    }
    final ProveStackFrame parentFrame = proveStack.frameAt(stackSize - 2);
    final JProlChoicePoint parentGoal = parentFrame.pendingResumeGoal;
    if (parentGoal == null) {
      return;
    }

    parentGoal.clauseIterator = null;
    activeSelf.flags &= ~FLAG_PROPAGATES_CUT;

    if (cpResult == CP_FAIL || stackSize < 3 || activeSelf != root || activeSelf.isTrace()) {
      return;
    }

    final JProlChoicePoint parentSelf = parentFrame.choicePoint;
    final JProlChoicePoint parentRoot = parentSelf.rootChoicePoint;
    if (parentSelf != parentRoot
        || parentSelf.isTrace()
        || parentGoal != parentRoot.parentCp
        || parentGoal.nextAndTerm != null
        || parentGoal.nextAndTermForNextGoal != null
        || !parentGoal.hasNoPriorAlternatives()) {
      return;
    }

    final JProlChoicePoint grandParentGoal = proveStack.frameAt(stackSize - 3).pendingResumeGoal;
    if (parentSelf.hasPendingCallerCut()) {
      grandParentGoal.clauseIterator = null;
    }
    if (parentGoal.thisConnector != null
        && !parentGoal.childConnectingTerm.unifyWith(parentGoal.thisConnector)) {
      throw new ProlCriticalError("Critical error #980235");
    }
    grandParentGoal.nextCp = activeSelf;
    proveStack.collapseParentWithTop(activeSelf);
  }

  private static void replaceTopFrameForTailCall(
      final ProveStack proveStack,
      final JProlChoicePoint activeSelf,
      final JProlChoicePoint replacement
  ) {
    final JProlChoicePoint parentGoal = proveStack.frameAt(proveStack.size() - 2).pendingResumeGoal;
    if (activeSelf.hasPendingCallerCut()) {
      parentGoal.clauseIterator = null;
    }
    replacement.flags &= ~FLAG_PROPAGATES_CUT;
    parentGoal.nextCp = replacement;
    proveStack.replaceTopChoicePoint(replacement);
  }

  boolean proveIsolatedOnce(
      final Term groundedArg,
      final boolean propagateAssociatedObject,
      final boolean ignoreUnknown,
      final boolean rollbackOnSuccess
  ) {
    if (!this.isTrace() && !this.context.isTrace() && groundedArg.getTermType() == STRUCT) {
      final TermStruct subStruct = (TermStruct) groundedArg;
      final PredicateInvoker invoker = this.findProcessorInLibraries(subStruct);
      if (invoker.isPureDeterministicTest()) {
        return invoker.execute(this, subStruct);
      }
    }

    final JProlChoicePoint subGoal = this.context.makeChoicePoint(
        groundedArg,
        propagateAssociatedObject ? this.associatedObject : null
    );
    final boolean proved = (ignoreUnknown
        ? subGoal.proveIgnoringUnknownPredicates()
        : subGoal.prove()) != null;
    if (rollbackOnSuccess && proved) {
      subGoal.discardBindings();
    }
    return proved;
  }

  private boolean hasAlternativesFlag() {
    return (this.flags & FLAG_HAS_ALTERNATIVES) != 0;
  }

  private boolean hasPendingCallerCut() {
    return (this.flags & MASK_ACTIVE_CALLER_CUT) == MASK_ACTIVE_CALLER_CUT;
  }

  private JProlChoicePoint createChildChoicePoint(final Term goal) {
    return new JProlChoicePoint(
        this.context,
        goal,
        null,
        this.associatedObject,
        this.rootChoicePoint,
        this.isTrace(),
        this.isVerify(),
        null,
        true
    );
  }

  private JProlChoicePoint makeSubGoalChoicePoint(final Term subGoal) {
    return new JProlChoicePoint(
        this.context,
        subGoal,
        null,
        this.associatedObject,
        null,
        this.isTrace(),
        this.isVerify(),
        null,
        true
    );
  }

  private void ensureVarSnapshot() {
    if ((this.flags & FLAG_SNAPSHOT_INITIALIZED) != 0) {
      return;
    }
    this.flags |= FLAG_SNAPSHOT_INITIALIZED;
    JProlChoicePoint ancestor = this.prevCp;
    while (ancestor != null && (ancestor.flags & FLAG_SNAPSHOT_INITIALIZED) == 0) {
      ancestor = ancestor.prevCp;
    }
    if (ancestor != null) {
      this.varSnapshot = ancestor.varSnapshot == null
          ? null
          : ancestor.varSnapshot.snapshotCurrentState();
      return;
    }
    if (this != this.rootChoicePoint
        && (this.rootChoicePoint.flags & FLAG_SNAPSHOT_INITIALIZED) != 0) {
      this.varSnapshot = this.rootChoicePoint.varSnapshot == null
          ? null
          : this.rootChoicePoint.varSnapshot.snapshotCurrentState();
      return;
    }
    this.varSnapshot = VariableStateSnapshot.ofSubgoalTerms(
        this.rootChoicePoint.rootGroundedGoal,
        this.goalTerm,
        this.nextAndTerm);
  }

  private boolean hasNoPriorAlternatives() {
    JProlChoicePoint cursor = this.prevCp;
    while (cursor != null) {
      if (cursor.hasAlternativesFlag()) {
        return false;
      }
      cursor = cursor.prevCp;
    }
    this.prevCp = null;
    return true;
  }

  private boolean isInTailPosition(
      final ProveStack proveStack,
      final JProlChoicePoint activeSelf,
      final JProlChoicePoint root
  ) {
    return proveStack.size() >= 2
        && activeSelf == root
        && !activeSelf.isTrace()
        && this == root.parentCp
        && this.nextAndTerm == null
        && this.nextAndTermForNextGoal == null
        && this.hasNoPriorAlternatives();
  }

  private Map<String, TermVar> resolveVariablesMap() {
    Map<String, TermVar> resolved = this.variables;
    if (resolved == null) {
      resolved = this.rootGroundedGoal == null
          ? Collections.emptyMap()
          : this.rootGroundedGoal.findAllNamedVariables();
      this.variables = resolved;
    }
    return resolved;
  }

  private void clearAlternativesAndPrev() {
    this.flags &= ~FLAG_HAS_ALTERNATIVES;
    this.prevCp = null;
  }

  /**
   * Whether this choice point is trace.
   *
   * @return {@code true} when the condition holds
   */
  public boolean isTrace() {
    return (this.flags & FLAG_TRACE) != 0;
  }

  /**
   * Whether this choice point is verify.
   *
   * @return {@code true} when the condition holds
   */
  public boolean isVerify() {
    return (this.flags & FLAG_VERIFY) != 0;
  }

  /**
   * Named variables in the current goal that already have a ground value.
   *
   * @return the result
   */
  public Map<String, Term> findAllGroundedVars() {
    if (this != this.rootChoicePoint) {
      return this.rootChoicePoint.findAllGroundedVars();
    }
    final Map<String, TermVar> namedVars = this.resolveVariablesMap();
    return namedVars.isEmpty()
        ? new HashMap<>()
        : namedVars.entrySet()
        .stream()
        .filter(entry -> entry.getValue().isGround())
        .collect(toMap(Map.Entry::getKey, entry -> entry.getValue().makeClone()));
  }

  /**
   * Text of the current goal with grounded named variables filled in.
   *
   * @return the result
   */
  public String forTrace() {
    final String goalText = this.goalTerm.forWrite();
    final Map<String, Term> grounded = this.findAllGroundedVars();
    if (grounded.isEmpty()) {
      return goalText;
    }
    final String bindings = grounded.entrySet().stream()
        .sorted(Map.Entry.comparingByKey())
        .map(entry -> entry.getKey() + " = " + entry.getValue().forWrite())
        .collect(joining(", "));
    return goalText + "  [" + bindings + ']';
  }

  @Override
  public String toString() {
    return (this.isCompleted() ? "Completed " : "Active ") + "Goal(" + this.goalTerm.toString()
        + ')';
  }

  /**
   * Named variable in the current goal, or empty when the goal has none of that name.
   *
   * @param name name to resolve
   * @return the value when present, otherwise empty
   */
  public Optional<TermVar> findVar(final String name) {
    requireNonNull(name);
    final Map<String, TermVar> namedVars = this.resolveVariablesMap();
    return namedVars.isEmpty() ? Optional.empty() : Optional.ofNullable(namedVars.get(name));
  }

  /**
   * Replaces the goal at the end of the current conjunction.
   *
   * @param goal choice point proving this goal
   * @return the result
   */
  public JProlChoicePoint replaceLastGoalAtChain(final Term goal) {
    final JProlChoicePoint newGoal = this.createChildChoicePoint(goal);
    this.takePlaceOfPreviousGoal(newGoal);
    return newGoal;
  }

  private void takePlaceOfPreviousGoal(final JProlChoicePoint newGoal) {
    final JProlChoicePoint replaced = newGoal.prevCp;
    if (replaced == null) {
      return;
    }
    newGoal.prevCp = replaced.prevCp;
    newGoal.nextAndTerm = replaced.nextAndTerm;
    newGoal.nextAndTermForNextGoal = replaced.nextAndTermForNextGoal;
  }

  /**
   * Get associated object.
   *
   * @param <T> expected type of the associated object
   * @return associated object, can be null
   * @since 3.0.0
   */
  @SuppressWarnings("unchecked")
  public <T> T getAssociatedObject() {
    return (T) this.associatedObject;
  }

  /**
   * Get the special field value, it saves some temporary data between calls.
   *
   * @param <T> expected type of the internal value
   * @return saved value
   */
  @SuppressWarnings("unchecked")
  public <T> T getInternalObject() {
    return (T) this.internalAuxiliaryObject;
  }

  /**
   * Special field to save some temporary data between calls.
   *
   * @param obj object to be saved, can be null
   */
  public void setInternalObject(final Object obj) {
    this.internalAuxiliaryObject = obj;
  }

  /**
   * Goal being proved.
   *
   * @return the result
   */
  public Term getGoalTerm() {
    return this.goalTerm;
  }

  /**
   * Context that is proving this goal.
   *
   * @return the result
   */
  public JProlContext getContext() {
    return this.context;
  }

  /**
   * Prove current goal.
   *
   * @return proved term or null if no result.
   */
  public Term prove() {
    if (this.context.isDisposed()) {
      throw new ProlHaltExecutionException("Context disposed", 0, SourcePosition.UNKNOWN);
    }
    return this.proveWithPooledStack(true);
  }

  /**
   * Proves this goal and treats an unknown predicate as failure instead of an error.
   *
   * @return the result
   */
  public Term proveIgnoringUnknownPredicates() {
    return this.proveWithPooledStack(false);
  }

  private Term proveWithPooledStack(final boolean notifyUnknownPredicates) {
    final ProveStack stack;
    final boolean borrowedReusable;
    if ((this.flags & FLAG_PROVE_STACK_IN_USE) == 0) {
      if (this.reusableProveStack == null) {
        this.reusableProveStack = new ProveStack(this.context.getMaxProveStackDepth());
      }
      this.flags |= FLAG_PROVE_STACK_IN_USE;
      borrowedReusable = true;
      stack = this.reusableProveStack;
    } else {
      borrowedReusable = false;
      stack = new ProveStack(this.context.getMaxProveStackDepth());
    }
    try {
      final BiConsumer<String, Term> consumer = notifyUnknownPredicates
          ? stack.getUnknownPredicateReporter()
          : NULL_UNDEFINED_PREDICATE_CONSUMER;
      return this.proveNext(consumer, stack);
    } finally {
      stack.clear();
      if (borrowedReusable) {
        this.flags &= ~FLAG_PROVE_STACK_IN_USE;
      }
    }
  }

  private Term proveNext(
      final BiConsumer<String, Term> unknownPredicateConsumer,
      final ProveStack proveStack
  ) {
    proveStack.push(this);

    stackLoop:
    while (!proveStack.isEmpty()) {
      Term frameResult = null;

      mainWhile:
      while (true) {
        final ProveStackFrame topFrame = proveStack.peek();
        final JProlChoicePoint activeSelf = topFrame.choicePoint;
        final JProlChoicePoint root = activeSelf.rootChoicePoint;
        final JProlContext ctx = activeSelf.context;

        if (ctx.isDisposed()) {
          throw new ProlChoicePointInterruptedException("detected context dispose during prove",
              activeSelf);
        }

        JProlChoicePoint goalToProcess;
        final boolean resumeAfterSubgoal = topFrame.subgoalOutcomePending;
        if (resumeAfterSubgoal) {
          goalToProcess = topFrame.pendingResumeGoal;
        } else {
          goalToProcess = root.parentCp;
          if (goalToProcess == null) {
            break mainWhile;
          }
          if (!goalToProcess.hasAlternativesFlag()) {
            if (goalToProcess.isTrace()) {
              traceFail(goalToProcess);
            }
            root.parentCp = goalToProcess.prevCp;
            continue mainWhile;
          }
        }

        try {
          if (!resumeAfterSubgoal && goalToProcess.isTrace()) {
            traceCallOrRedo(goalToProcess);
          }
          int cpResult = CP_FAIL;
          boolean internalLoop = true;
          boolean firstIteration = true;

          while (internalLoop) {
            if (!firstIteration && ctx.isDisposed()) {
              throw new ProlChoicePointInterruptedException("context disposed", goalToProcess);
            }
            firstIteration = false;

            if ((goalToProcess.flags & FLAG_NEEDS_SNAPSHOT_RESET) != 0) {
              if (goalToProcess.varSnapshot != null) {
                goalToProcess.varSnapshot.resetToState();
              }
            } else {
              goalToProcess.flags |= FLAG_NEEDS_SNAPSHOT_RESET;
            }

            if (topFrame.subgoalOutcomePending) {
              goalToProcess = topFrame.pendingResumeGoal;
              final Term solvedTerm = topFrame.pendingSubgoalResult;
              topFrame.clearOutcome();

              final JProlChoicePoint finishedChild = goalToProcess.nextCp;
              if (finishedChild.hasPendingCallerCut()) {
                goalToProcess.clauseIterator = null;
              }

              if (solvedTerm == null) {
                goalToProcess.nextCp = null;
                if (goalToProcess.clauseIterator == null) {
                  goalToProcess.resetLogicalAlternativesFlag();
                  break;
                }
                continue;
              }

              final boolean childCompleted = finishedChild.isCompleted();
              if (!childCompleted || goalToProcess.clauseIterator != null) {
                goalToProcess.ensureVarSnapshot();
              }
              if (goalToProcess.thisConnector != null
                  && !goalToProcess.thisConnector.unifyWith(goalToProcess.childConnectingTerm)) {
                throw new ProlCriticalError("Critical error #980234");
              }
              if (childCompleted) {
                goalToProcess.nextCp = null;
                if (goalToProcess.clauseIterator == null) {
                  goalToProcess.resetLogicalAlternativesFlag();
                }
              }
              cpResult = CP_SUCCESS;
              break;
            }

            if (goalToProcess.nextCp != null) {
              topFrame.watchChild(goalToProcess);
              proveStack.push(goalToProcess.nextCp);
              continue stackLoop;
            }

            final Term theTerm =
                goalToProcess.goalTerm.tryGroundOrDefault(goalToProcess.goalTerm);

            if (goalToProcess.clauseIterator != null) {
              final int stepResult = goalToProcess.processNextClause(
                  theTerm,
                  goalToProcess.isInTailPosition(proveStack, activeSelf, root));
              if (stepResult == RS_TAIL_CALL) {
                replaceTopFrameForTailCall(proveStack, activeSelf, goalToProcess.nextCp);
                continue stackLoop;
              }
              if (stepResult == RS_PUSH_SUBGOAL) {
                topFrame.watchChild(goalToProcess);
                proveStack.push(goalToProcess.nextCp);
                continue stackLoop;
              }
              if (stepResult == RS_SUCCESS) {
                cpResult = CP_SUCCESS;
              }
              break;
            }

            switch (theTerm.getTermType()) {
              case ATOM: {
                cpResult = goalToProcess.resolveAtom(theTerm);
                internalLoop = false;
              }
              break;
              case STRUCT: {
                final TermStruct struct = (TermStruct) theTerm;
                if (struct.isClause()) {
                  goalToProcess.enqueueClauseSubgoal(struct);
                  topFrame.watchChild(goalToProcess);
                  proveStack.push(goalToProcess.nextCp);
                  continue stackLoop;
                }
                final int solved = goalToProcess.solveNonClauseStruct(
                    struct,
                    unknownPredicateConsumer,
                    proveStack,
                    activeSelf,
                    root);
                if (solved == CP_TAIL_CALL) {
                  replaceTopFrameForTailCall(proveStack, activeSelf, goalToProcess.nextCp);
                  continue stackLoop;
                }
                if (solved == CP_PUSH_SUBGOAL) {
                  topFrame.watchChild(goalToProcess);
                  proveStack.push(goalToProcess.nextCp);
                  continue stackLoop;
                }
                cpResult = solved;
                internalLoop = false;
              }
              break;
              default: {
                internalLoop = false;
                goalToProcess.resetLogicalAlternativesFlag();
              }
              break;
            }
          }

          if (activeSelf.hasPendingCallerCut()) {
            propagateCutAndTryCollapseParent(proveStack, activeSelf, root, cpResult);
          }

          if (!this.applyCpResult(cpResult, activeSelf, root, goalToProcess)) {
            frameResult = root.goalTerm;
            break mainWhile;
          }
        } catch (StackOverflowError ex) {
          throw new ProlChoicePointStackOverflowException(
              "Caught stack overflow error during prove", activeSelf);
        }
      }

      proveStack.drop();
      if (proveStack.isEmpty()) {
        return frameResult;
      }
      proveStack.peek().acceptSubgoal(frameResult);
    }

    return null;
  }

  private boolean applyCpResult(
      final int cpResult,
      final JProlChoicePoint activeSelf,
      final JProlChoicePoint root,
      final JProlChoicePoint goalToProcess
  ) {
    switch (cpResult) {
      case CP_FAIL:
        if (goalToProcess.isTrace()) {
          traceFail(goalToProcess);
        }
        root.parentCp = goalToProcess.prevCp;
        if (root.parentCp == null && root.varSnapshot != null) {
          root.varSnapshot.resetToState();
        }
        return true;
      case CP_SUCCESS: {
        if (goalToProcess.isTrace()) {
          traceExit(goalToProcess);
        }
        final JProlChoicePoint current = root.parentCp;
        final Term pendingAnd = current.nextAndTerm;
        if (pendingAnd == null) {
          if (!current.hasAlternativesFlag() && !activeSelf.isTrace()) {
            root.parentCp = current.prevCp;
          }
          return false;
        }
        this.advanceToNextConjunct(activeSelf, current, pendingAnd);
        return true;
      }
      case CP_STACK_CHANGED:
        return true;
      default:
        throw new AssertionError("Unexpected cpResult: " + cpResult);
    }
  }

  private void advanceToNextConjunct(
      final JProlChoicePoint activeSelf,
      final JProlChoicePoint current,
      final Term pendingAnd
  ) {
    final boolean currentExhausted = !current.hasAlternativesFlag();
    if (!activeSelf.isTrace() && current.nextAndTermForNextGoal == null) {
      final Term groundedNext = pendingAnd.tryGround();
      if (isConjunctionStruct(groundedNext)) {
        final TermStruct conj = (TermStruct) groundedNext;
        final JProlChoicePoint nextGoal =
            activeSelf.createChildChoicePoint(conj.getArgumentAt(0));
        nextGoal.nextAndTerm = conj.getArgumentAt(1);
        if (currentExhausted) {
          nextGoal.prevCp = current.prevCp;
        }
        return;
      }
    }

    final JProlChoicePoint nextGoal = activeSelf.createChildChoicePoint(pendingAnd);
    nextGoal.nextAndTerm = current.nextAndTermForNextGoal;
    if (currentExhausted && !activeSelf.isTrace()) {
      nextGoal.prevCp = current.prevCp;
    }
  }

  private void enqueueClauseSubgoal(final TermStruct struct) {
    final TermStruct structClone = (TermStruct) struct.makeClone();
    final Term head = structClone.getArgumentAt(0);
    final int arity = struct.getArity();

    this.thisConnector = struct.getArgumentAt(0);
    this.childConnectingTerm = head;
    this.nextCp = arity == 1
        ? this.makeSubGoalChoicePoint(head)
        : this.makeSubGoalChoicePoint(structClone.getArgumentAt(1));
  }

  private int solveNonClauseStruct(
      final TermStruct struct,
      final BiConsumer<String, Term> unknownPredicateConsumer,
      final ProveStack proveStack,
      final JProlChoicePoint activeSelf,
      final JProlChoicePoint root
  ) {
    final int control = this.tryDispatchBuiltInControl(struct);
    if (control != NOT_CONTROL) {
      return control;
    }
    final Term functor = struct.getFunctor();
    final PredicateInvoker foundProcessor = this.findProcessorInLibraries(struct);
    if (foundProcessor == PredicateInvoker.NULL_INVOKER || foundProcessor.isEvaluable()) {
      this.clauseIterator = this.context.getKnowledgeBase().iterate(
          IteratorType.ANY,
          struct,
          functor.getTermType() == OPERATOR
              ? NULL_UNDEFINED_PREDICATE_CONSUMER
              : unknownPredicateConsumer
      );
      if (!this.clauseIterator.hasNext()) {
        this.clauseIterator = null;
        this.resetLogicalAlternativesFlag();
        return CP_FAIL;
      }
      final int stepResult = this.processNextClause(
          struct,
          this.isInTailPosition(proveStack, activeSelf, root));
      if (stepResult == RS_TAIL_CALL) {
        return CP_TAIL_CALL;
      }
      if (stepResult == RS_PUSH_SUBGOAL) {
        return CP_PUSH_SUBGOAL;
      }
      return stepResult == RS_SUCCESS ? CP_SUCCESS : CP_FAIL;
    }
    if (foundProcessor.isDetermined()) {
      this.resetLogicalAlternativesFlag();
    } else if (!foundProcessor.doesChangeGoalChain()) {
      this.ensureVarSnapshot();
    }
    if (foundProcessor.execute(this, struct)) {
      return foundProcessor.doesChangeGoalChain() ? CP_STACK_CHANGED : CP_SUCCESS;
    }
    return CP_FAIL;
  }

  /**
   * Reset only internal flag that the choice point has logical alternatives.
   */
  public void resetLogicalAlternativesFlag() {
    this.flags &= ~FLAG_HAS_ALTERNATIVES;
  }

  /**
   * Drops alternatives of this goal only, the way {@code !!/0} does.
   */
  public void localCut() {
    this.clearAlternativesAndPrev();
  }

  /**
   * Drops alternatives between this goal and its parent, the way {@code !/0} does.
   */
  public void fullCut() {
    this.clearAlternativesAndPrev();
    this.rootChoicePoint.flags |= FLAG_CUT_ACTIVATED;
    this.rootChoicePoint.clauseIterator = null;
  }

  /**
   * Forgets the choice point that was current before this one.
   */
  public void resetPreviousChoicePoint() {
    this.prevCp = null;
  }

  /**
   * Drops bindings made by this attempt so a later alternative starts clean.
   */
  public void discardBindings() {
    if (this.varSnapshot != null) {
      this.varSnapshot.resetToState();
    }
  }

  /**
   * Keeps alternatives outside an if-then so a cut inside the condition does not drop them.
   *
   * @param thenGoal goal of the then-branch whose surrounding alternatives must be kept
   */
  public void retainChoicesOutsideIfThen(final JProlChoicePoint thenGoal) {
    final JProlChoicePoint disjunction = thenGoal.prevCp;
    if (disjunction != null && disjunction.internalAuxiliaryObject == this) {
      thenGoal.prevCp = disjunction.prevCp;
      disjunction.flags &= ~FLAG_HAS_ALTERNATIVES;
    }
  }

  private int tryDispatchBuiltInControl(final TermStruct struct) {
    final int arity = struct.getArity();
    if (arity == 2) {
      final String name = struct.getFunctor().getText();
      if (name.length() != 1) {
        return NOT_CONTROL;
      }
      final char ch = name.charAt(0);
      if (ch == ',') {
        return this.scheduleConjunction(struct);
      }
      if (ch == ';') {
        return this.scheduleDisjunction(struct);
      }
      return NOT_CONTROL;
    }
    if (arity == 0) {
      final String name = struct.getFunctor().getText();
      if ("!".equals(name)) {
        this.fullCut();
        return CP_SUCCESS;
      }
      if ("!!".equals(name)) {
        this.localCut();
        return CP_SUCCESS;
      }
    }
    return NOT_CONTROL;
  }

  private int scheduleConjunction(final TermStruct struct) {
    final Term existingAnd = this.nextAndTerm;
    final Term existingAfterAnd = this.nextAndTermForNextGoal;
    final JProlChoicePoint leftSubGoal = this.replaceLastGoalAtChain(struct.getArgumentAt(0));
    leftSubGoal.nextAndTerm = struct.getArgumentAt(1);
    leftSubGoal.nextAndTermForNextGoal = existingAnd == null
        ? null
        : (existingAfterAnd == null
        ? existingAnd
        : newStruct(struct.getFunctor(), existingAnd, existingAfterAnd));
    return CP_STACK_CHANGED;
  }

  private int scheduleDisjunction(final TermStruct struct) {
    if (this.internalAuxiliaryObject == null) {
      this.ensureVarSnapshot();
      final JProlChoicePoint leftSubbranch = this.createChildChoicePoint(struct.getArgumentAt(0));
      leftSubbranch.nextAndTerm = this.nextAndTerm;
      this.internalAuxiliaryObject = leftSubbranch;
    } else {
      this.takePlaceOfPreviousGoal(this.createChildChoicePoint(struct.getArgumentAt(1)));
    }
    return CP_STACK_CHANGED;
  }

  private int resolveAtom(final Term theTerm) {
    final String text = theTerm.getText();

    if (this.context.hasZeroArityPredicateForName(text)) {
      this.resetLogicalAlternativesFlag();
      return CP_SUCCESS;
    }

    this.context.notifyAboutUndefinedPredicate(this, theTerm.getSignature(), theTerm);
    this.resetLogicalAlternativesFlag();

    return CP_FAIL;
  }

  private int processNextClause(final Term theTerm, final boolean tailPosition) {
    while (this.clauseIterator.hasNext()) {
      final TermStruct nextClause = this.clauseIterator.next();
      if (!nextClause.isClause()) {
        final boolean moreClauses = this.clauseIterator.hasNext();
        if (moreClauses) {
          this.ensureVarSnapshot();
        }
        if (theTerm.unifyWith(nextClause)) {
          if (!moreClauses) {
            this.clauseIterator = null;
            this.resetLogicalAlternativesFlag();
          }
          return RS_SUCCESS;
        }
        if (!moreClauses) {
          this.clauseIterator = null;
          this.resetLogicalAlternativesFlag();
          return RS_FAIL;
        }
        this.discardBindings();
        continue;
      }

      final boolean isClauseQuery = ((TermStruct) theTerm).isClause();
      final Term goalStructTarget = isClauseQuery
          ? ((TermStruct) theTerm).getArgumentAt(0)
          : theTerm;
      final Term clauseHead = nextClause.getArgumentAt(0);

      if (tailPosition && !isClauseQuery && !this.clauseIterator.hasNext()) {
        this.clauseIterator = null;
        this.resetLogicalAlternativesFlag();
        if (!clauseHead.unifyWith(goalStructTarget)) {
          return RS_FAIL;
        }
        this.thisConnector = null;
        this.childConnectingTerm = null;
        this.nextCp = this.makeSubGoalChoicePoint(nextClause.getArgumentAt(1));
        return RS_TAIL_CALL;
      }

      final Term goalTermForEqu = GoalCloner.cloneUnboundVariables(goalStructTarget);
      if (!goalTermForEqu.unifyWith(clauseHead)) {
        continue;
      }

      if (goalTermForEqu == goalStructTarget) {
        this.thisConnector = null;
        this.childConnectingTerm = null;
      } else {
        this.thisConnector = goalStructTarget;
        this.childConnectingTerm = clauseHead;
      }

      if (this.clauseIterator.hasNext()) {
        this.ensureVarSnapshot();
      } else {
        this.clauseIterator = null;
      }
      this.nextCp = this.makeSubGoalChoicePoint(nextClause.getArgumentAt(1));
      return RS_PUSH_SUBGOAL;
    }

    this.clauseIterator = null;
    this.resetLogicalAlternativesFlag();
    return RS_FAIL;
  }

  PredicateInvoker findProcessorInLibraries(final TermStruct structure) {
    PredicateInvoker processor = structure.getPredicateProcessor();
    if (processor == null) {
      processor = this.context.findProcessor(structure);
      structure.setPredicateProcessor(processor);
    }
    return processor;
  }

  /**
   * Whether this choice point is completed.
   *
   * @return {@code true} when the condition holds
   */
  public boolean isCompleted() {
    return this.rootChoicePoint.parentCp == null || !this.hasAlternativesFlag();
  }

  @Override
  public int compare(final Term term1, final Term term2) {
    if (term1 == term2) {
      return 0;
    }

    final Term g1 = term1.tryGround();
    final Term g2 = term2.tryGround();

    if (g1 == g2) {
      return 0;
    }
    return this.compareGroundedTerms(g1, g2);
  }

  private int compareGroundedTerms(final Term g1, final Term g2) {
    switch (g1.getTermType()) {
      case ATOM:
        return this.compareGroundedAtomTo(g1, g2);
      case LIST:
      case STRUCT:
        return this.compareGroundedCompoundTo(g1, g2);
      case VAR: {
        if (g2.getTermType() != VAR) {
          return -1;
        }

        final TermVar canonicalLeft = ((TermVar) g1).findUngroundVariable();
        final TermVar canonicalRight = ((TermVar) g2).findUngroundVariable();
        if (canonicalLeft != null && canonicalLeft == canonicalRight) {
          return 0;
        }
        final Term orderedLeft = canonicalLeft == null ? g1 : canonicalLeft;
        final Term orderedRight = canonicalRight == null ? g2 : canonicalRight;
        final int byName = orderedLeft.getText().compareTo(orderedRight.getText());
        if (byName != 0) {
          return byName;
        }
        if (!orderedLeft.isAnonymous() && !orderedRight.isAnonymous()) {
          return 0;
        }

        return Integer.compare(identityHashCode(orderedLeft), identityHashCode(orderedRight));
      }
      default:
        return 1;
    }
  }

  private int compareGroundedAtomTo(final Term g1, final Term g2) {
    if (g2 instanceof CompoundTerm) {
      if (g2.isNullList()) {
        return g1 instanceof NumericTerm ? -1 : 1;
      }
      return -1;
    }
    if (g2.getTermType() == ATOM) {
      return this.compareTwoAtoms(g1, g2);
    }
    return 1;
  }

  private int compareTwoAtoms(final Term g1, final Term g2) {
    if (g1 instanceof NumericTerm) {
      if (g2 instanceof NumericTerm) {
        return ((NumericTerm) g1).compare((NumericTerm) g2);
      }
      return -1;
    }
    return g2 instanceof NumericTerm ? 1 : g1.getText().compareTo(g2.getText());
  }

  private int compareGroundedCompoundTo(final Term g1, final Term g2) {
    if (g2 instanceof CompoundTerm) {
      return this.compareStructs((TermStruct) g1, (TermStruct) g2);
    }
    if (g1.isNullList()) {
      return g2 instanceof NumericTerm || g2.getTermType() == VAR ? 1 : -1;
    }
    return 1;
  }

  private int compareStructs(final TermStruct first, final TermStruct second) {
    TermStruct struct1 = first;
    TermStruct struct2 = second;

    while (true) {
      final int arity1 = struct1.isNullList() ? 0 : struct1.getArity();
      final int arity2 = struct2.isNullList() ? 0 : struct2.getArity();

      int compareResult = Integer.compare(arity1, arity2);
      if (compareResult != 0) {
        return compareResult;
      }

      compareResult = struct1.getFunctor().getText().compareTo(struct2.getFunctor().getText());
      if (compareResult != 0 || arity1 == 0) {
        return compareResult;
      }

      final int lastIndex = arity1 - 1;
      for (int i = 0; i < lastIndex; i++) {
        compareResult = this.compare(struct1.getArgumentAt(i), struct2.getArgumentAt(i));
        if (compareResult != 0) {
          return compareResult;
        }
      }

      final Term lastLeft = struct1.getArgumentAt(lastIndex);
      final Term lastRight = struct2.getArgumentAt(lastIndex);
      if (lastLeft == lastRight) {
        return 0;
      }
      final Term g1 = lastLeft.tryGround();
      final Term g2 = lastRight.tryGround();
      if (g1 == g2) {
        return 0;
      }
      if (g1 instanceof CompoundTerm && g2 instanceof CompoundTerm) {
        struct1 = (TermStruct) g1;
        struct2 = (TermStruct) g2;
        continue;
      }
      return this.compareGroundedTerms(g1, g2);
    }
  }
}
