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

package com.igormaznitsa.jprol.kbase.inmemory;

import static com.igormaznitsa.jprol.data.TermType.ATOM;
import static com.igormaznitsa.jprol.data.TermType.VAR;
import static com.igormaznitsa.jprol.data.Terms.newStruct;
import static com.igormaznitsa.jprol.utils.ProlUtils.makeCloseableIterator;
import static java.lang.Integer.parseInt;
import static java.util.Objects.requireNonNull;

import com.igormaznitsa.jprol.data.Term;
import com.igormaznitsa.jprol.data.TermOperator;
import com.igormaznitsa.jprol.data.TermOperatorContainer;
import com.igormaznitsa.jprol.data.TermStruct;
import com.igormaznitsa.jprol.data.Terms;
import com.igormaznitsa.jprol.exceptions.ProlInstantiationErrorException;
import com.igormaznitsa.jprol.exceptions.ProlKnowledgeBaseException;
import com.igormaznitsa.jprol.kbase.IteratorType;
import com.igormaznitsa.jprol.kbase.KnowledgeBase;
import com.igormaznitsa.jprol.kbase.RetractCursor;
import com.igormaznitsa.jprol.kbase.inmemory.items.InMemoryItem;
import com.igormaznitsa.jprol.logic.JProlContext;
import com.igormaznitsa.jprol.logic.triggers.JProlTriggerType;
import com.igormaznitsa.jprol.utils.CloseableIterator;
import com.igormaznitsa.jprol.utils.OperatorIterator;
import com.igormaznitsa.jprol.utils.ProlAssertions;
import com.igormaznitsa.jprol.utils.ProlUtils;
import com.igormaznitsa.prologparser.tokenizer.OpAssoc;
import java.io.PrintWriter;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Collections;
import java.util.HashMap;
import java.util.Iterator;
import java.util.List;
import java.util.Map;
import java.util.Map.Entry;
import java.util.concurrent.ConcurrentHashMap;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.function.BiConsumer;
import java.util.function.BiFunction;
import java.util.function.Consumer;
import java.util.function.Supplier;
import java.util.stream.Collectors;

/**
 * In-memory store of dynamic clauses and user operators.
 */
public abstract class AbstractInMemoryKnowledgeBase implements KnowledgeBase {

  private static final Term CLAUSE_FUNCTOR = Terms.newAtom(":-");

  /**
   * Identity of this base.
   */
  protected final String knowledgeBaseId;
  /**
   * User-defined operators keyed by name.
   */
  protected final Map<String, TermOperatorContainer> operatorTable;
  /**
   * Clauses keyed by predicate indicator.
   */
  protected final Map<String, List<InMemoryItem>> predicateTable;
  /**
   * Read-only view of the clauses keyed by predicate indicator.
   */
  protected final Map<String, List<InMemoryItem>> unmodifablePredicateTable;
  /**
   * Factory for the list that stores one predicate's clauses.
   */
  protected final Supplier<List<InMemoryItem>> itemListSupplier;
  private final Map<String, CachedClauseSet> clauseCache;
  private final Map<String, AtomicInteger> clauseEpochs;
  private final AtomicInteger kbMutationStamp = new AtomicInteger();

  /**
   * Creates a new AbstractInMemoryKnowledgeBase.
   *
   * @param baseId                 identity of the knowledge base
   * @param base                   base to copy, or {@code null} for an empty base
   * @param operatorTableSupplier  the operator table supplier
   * @param predicateTableSupplier the predicate table supplier
   * @param itemListSupplier       the item list supplier
   */
  public AbstractInMemoryKnowledgeBase(
      final String baseId,
      final AbstractInMemoryKnowledgeBase base,
      final Supplier<Map<String, TermOperatorContainer>> operatorTableSupplier,
      final Supplier<Map<String, List<InMemoryItem>>> predicateTableSupplier,
      final Supplier<List<InMemoryItem>> itemListSupplier) {
    this.knowledgeBaseId = requireNonNull(baseId, "Knowledge base id must not be null");

    this.operatorTable = operatorTableSupplier.get();
    this.predicateTable = predicateTableSupplier.get();
    this.itemListSupplier = itemListSupplier;
    this.unmodifablePredicateTable = Collections.unmodifiableMap(this.predicateTable);
    this.clauseCache = this.operatorTable instanceof ConcurrentHashMap
        ? new ConcurrentHashMap<>()
        : new HashMap<>();
    this.clauseEpochs = this.operatorTable instanceof ConcurrentHashMap
        ? new ConcurrentHashMap<>()
        : new HashMap<>();

    if (base != null) {
      for (final Entry<String, TermOperatorContainer> item : base.operatorTable.entrySet()) {
        this.operatorTable.put(item.getKey(), (TermOperatorContainer) item.getValue().makeClone());
      }
      base.predicateTable.forEach((key, value) -> {
        final List<InMemoryItem> list = this.itemListSupplier.get();
        list.addAll(value);
        this.predicateTable.put(key, list);
      });
    }
  }

  @Override
  public void clear() {
    this.operatorTable.clear();
    this.predicateTable.clear();
    this.clauseCache.clear();
    this.clauseEpochs.clear();
    this.kbMutationStamp.incrementAndGet();
  }

  /**
   * Writes every stored clause as Prolog source.
   *
   * @param writer destination of the printed text
   */
  public void printStateAsSource(final PrintWriter writer) {
    this.predicateTable.entrySet().stream()
        .flatMap(e -> {
          writer.println(String.format("%n%% signature '%s'", e.getKey()));
          return e.getValue().stream();
        })
        .forEach(i -> writer.println(String.format("%s.", i.getClause().toSrcString())));
  }

  /**
   * Stored clauses keyed by predicate indicator. The map cannot be modified.
   *
   * @return the result
   */
  public Map<String, List<InMemoryItem>> getStorage() {
    return this.unmodifablePredicateTable;
  }

  @Override
  public String getId() {
    return this.knowledgeBaseId;
  }

  @Override
  public boolean removeOperator(final String name, final OpAssoc type) {
    final TermOperatorContainer container = this.operatorTable.get(name);
    boolean result = false;
    if (container != null) {
      final TermOperatorContainer newContainer = container.removeType(type);
      if (newContainer != container) {
        this.operatorTable.put(name, newContainer);
        result = true;
      }
    }
    return result;
  }

  @Override
  public void addOperator(final JProlContext context, final TermOperator operator) {
    final String operatorName = operator.getText();
    if (context.isSystemOperator(operatorName)) {
      throw new SecurityException("Attempt to override a system operator [" + operatorName + ']');
    }

    TermOperatorContainer container = this.operatorTable.get(operatorName);
    if (container == null) {
      container = TermOperatorContainer.makeFor(operator, operator.getSourcePosition());
      this.operatorTable.put(operatorName, container);
    } else {
      container = container.makeFor(operator);
      if (container == null) {
        throw new IllegalStateException(
            "Attempt to redefine operator for type already presented in container: " + operator);
      } else {
        this.operatorTable.put(operatorName, container);
      }
    }
  }

  @Override
  public TermOperatorContainer findOperatorForName(final JProlContext context, final String name) {
    final TermOperatorContainer systemOperator = context.findSystemOperatorForName(name);
    return systemOperator == null ? this.operatorTable.get(name) : systemOperator;
  }

  @Override
  public boolean hasOperatorStartsWith(final JProlContext context, final String str) {
    if (context.hasSystemOperatorStartsWith(str)) {
      return true;
    }
    for (final String s : this.operatorTable.keySet()) {
      if (s.startsWith(str)) {
        return true;
      }
    }
    return false;
  }

  @Override
  public CloseableIterator<TermOperator> makeOperatorIterator() {
    return new OperatorIterator(this.operatorTable.values().iterator());
  }

  private boolean assertClause(
      final JProlContext context,
      final TermStruct clause,
      final boolean asFirst
  ) {
    try {
      final String uid;
      if (clause.isClause()) {
        Term leftPart = clause.getArgumentAt(0).tryGround();
        final Term rightPart =
            clause.getArity() == 2 ? clause.getArgumentAt(1).tryGround() : null;

        if (rightPart != null) {
          if (rightPart.getTermType() == VAR) {
            if (!leftPart.containsNamedVariable(rightPart.getText())) {
              throw new ProlInstantiationErrorException(
                  "Arguments are not sufficiently instantiated: " + rightPart, clause);
            }
          } else {
            ProlAssertions.assertCallable(rightPart);
          }
        }

        if (leftPart.getTermType() == ATOM) {
          leftPart = newStruct(leftPart);
          clause.setArgumentAt(0, leftPart);
        }
        uid = leftPart.getSignature();
      } else {
        uid = clause.getSignature();
      }

      final List<InMemoryItem> list =
          this.predicateTable.computeIfAbsent(uid, x -> this.itemListSupplier.get());
      if (asFirst) {
        list.add(0, InMemoryItem.fromClause(clause));
      } else {
        list.add(InMemoryItem.fromClause(clause));
      }
      this.clauseSetChanged(uid);
      if (context.hasTrigger(uid, JProlTriggerType.TRIGGER_ASSERT)) {
        context.notifyTriggersForSignature(uid, clause, JProlTriggerType.TRIGGER_ASSERT);
      }

      return true;
    } catch (IllegalArgumentException ex) {
      throw new ProlKnowledgeBaseException(
          "You can't add such atom into the base [" + clause.toSrcString() + ']', ex);
    }
  }

  @Override
  public CloseableIterator<TermStruct> iterate(
      final IteratorType type,
      final TermStruct template,
      final BiConsumer<String, Term> unknownPredicateConsumer
  ) {
    final String uid = template.getSignature();
    final CachedClauseSet fastCached = this.clauseCache.get(uid);
    if (fastCached != null && fastCached.kbStamp == this.kbMutationStamp.get()) {
      return fastCached.openIterator(type, template);
    }
    final List<InMemoryItem> list = this.predicateTable.get(uid);
    if (list == null) {
      unknownPredicateConsumer.accept(uid, template);
      return InMemoryClauseIterator.EMPTY_CLAUSE_ITERATOR;
    }
    return this.cachedClauseSet(uid, list).openIterator(type, template);
  }

  @Override
  public CloseableIterator<TermStruct> iterateSignatures(final TermStruct indicator) {
    return makeCloseableIterator(this.predicateTable.keySet()
        .stream()
        .map(key -> {
          final int index = key.lastIndexOf('/');
          return newStruct(ProlUtils.SIGNATURE_OPERATOR,
              Terms.newAtom(key.substring(0, index)),
              Terms.newLong(parseInt(key.substring(index + 1))));
        })
        .filter(indicator::isUnifiableWith)
        .collect(Collectors.toList()).iterator(), () -> {
    });
  }

  @Override
  public CloseableIterator<TermStruct> iterate(
      final String signature,
      final Consumer<String> unknownPredicateConsumer) {
    final List<InMemoryItem> list = this.predicateTable.get(signature);

    if (list == null) {
      unknownPredicateConsumer.accept(signature);
      return InMemoryClauseIterator.EMPTY_CLAUSE_ITERATOR;
    }
    final Iterator<InMemoryItem> items =
        Arrays.asList(this.cachedClauseSet(signature, list).items).iterator();
    return new CloseableIterator<>() {
      @Override
      public void close() {
      }

      @Override
      public boolean hasNext() {
        return items.hasNext();
      }

      @Override
      public TermStruct next() {
        return items.next().getClause();
      }
    };
  }

  @Override
  public boolean assertZ(final JProlContext context, final TermStruct clause) {
    return this.assertClause(context, clause, false);
  }

  @Override
  public boolean assertA(final JProlContext context, final TermStruct clause) {
    return this.assertClause(context, clause, true);
  }

  @Override
  public boolean retractAll(final JProlContext context, final TermStruct clause) {
    boolean result = false;

    final String signature = this.clauseHead(clause).getSignature();
    final List<InMemoryItem> list = this.predicateTable.get(signature);

    if (list != null) {
      final CachedClauseSet snapshot = this.cachedClauseSet(signature, list);
      if (context.hasTrigger(signature, JProlTriggerType.TRIGGER_RETRACT)) {
        result = this.internalRetractAll(list, snapshot, clause, x ->
            context.notifyTriggersForSignature(signature, x.getHead(),
                JProlTriggerType.TRIGGER_RETRACT));
      } else {
        result = this.internalRetractAll(list, snapshot, clause, x -> {
        });
      }
      if (result && list.isEmpty()) {
        this.predicateTable.remove(signature);
      }
      if (result) {
        this.clauseSetChanged(signature);
      }
    }

    return result;
  }

  private boolean internalRetractAll(
      final List<InMemoryItem> list,
      final CachedClauseSet snapshot,
      final TermStruct clause,
      final Consumer<InMemoryItem> removeConsumer
  ) {
    final List<InMemoryItem> foundForRemove = new ArrayList<>();
    final boolean result;
    try (InMemoryClauseIterator iterator =
             new InMemoryClauseIterator(IteratorType.ANY, snapshot.items, snapshot.firstArgForms,
                 clause)) {
      while (iterator.hasNext()) {
        foundForRemove.add(iterator.nextItem());
      }
      result = !foundForRemove.isEmpty() && list.removeAll(foundForRemove);
    }
    foundForRemove.forEach(removeConsumer);
    return result;
  }

  private InMemoryItem internalRetractA(
      final List<InMemoryItem> list,
      final CachedClauseSet snapshot,
      final TermStruct clause
  ) {
    try (final InMemoryClauseIterator iterator =
             new InMemoryClauseIterator(IteratorType.ANY, snapshot.items, snapshot.firstArgForms,
                 clause)) {
      if (iterator.hasNext()) {
        final InMemoryItem item = iterator.nextItem();
        list.remove(item);
        return item;
      }
      return null;
    }
  }

  private InMemoryItem internalRetractZ(
      final List<InMemoryItem> list,
      final CachedClauseSet snapshot,
      final TermStruct clause
  ) {
    try (final InMemoryClauseIterator iterator =
             new InMemoryClauseIterator(IteratorType.ANY, snapshot.items, snapshot.firstArgForms,
                 clause)) {
      InMemoryItem foundLastItem = null;
      while (iterator.hasNext()) {
        foundLastItem = iterator.nextItem();
      }
      if (foundLastItem == null) {
        return null;
      }
      list.remove(foundLastItem);
      return foundLastItem;
    }
  }

  @Override
  public boolean retractA(final JProlContext context, final TermStruct clause) {
    return this.makeRetract(context, clause,
        (list, snap) -> this.internalRetractA(list, snap, clause));
  }

  @Override
  public boolean retractZ(final JProlContext context, final TermStruct clause) {
    return this.makeRetract(context, clause,
        (list, snap) -> this.internalRetractZ(list, snap, clause));
  }

  private boolean makeRetract(
      final JProlContext context,
      final TermStruct clause,
      final BiFunction<List<InMemoryItem>, CachedClauseSet, InMemoryItem> searchFunction
  ) {
    final String signature = this.clauseHead(clause).getSignature();
    final List<InMemoryItem> list = this.predicateTable.get(signature);
    final InMemoryItem result = list == null
        ? null
        : searchFunction.apply(list, this.cachedClauseSet(signature, list));

    if (result == null) {
      return false;
    }

    if (list.isEmpty()) {
      this.predicateTable.remove(signature);
    }
    this.clauseSetChanged(signature);
    this.bindRetracted(result, clause);
    if (context.hasTrigger(signature, JProlTriggerType.TRIGGER_RETRACT)) {
      context.notifyTriggersForSignature(signature, result.getHead(),
          JProlTriggerType.TRIGGER_RETRACT);
    }
    return true;
  }

  @Override
  public RetractCursor openRetract(final JProlContext context, final TermStruct clause) {
    final String signature = this.clauseHead(clause).getSignature();
    final List<InMemoryItem> live = this.predicateTable.get(signature);
    if (live == null || live.isEmpty()) {
      return RetractCursor.EMPTY;
    }
    final CachedClauseSet snapshot = this.cachedClauseSet(signature, live);
    final InMemoryClauseIterator visible = new InMemoryClauseIterator(
        IteratorType.ANY, snapshot.items, snapshot.firstArgForms, clause);
    return () -> this.retractFromGeneration(context, signature, live, visible, clause);
  }

  private boolean retractFromGeneration(final JProlContext context,
                                        final String signature,
                                        final List<InMemoryItem> live,
                                        final InMemoryClauseIterator visible,
                                        final TermStruct pattern) {
    while (visible.hasNext()) {
      final InMemoryItem item = visible.nextItem();
      if (!live.remove(item)) {
        continue;
      }
      if (live.isEmpty()) {
        this.predicateTable.remove(signature);
      }
      this.clauseSetChanged(signature);
      this.bindRetracted(item, pattern);
      if (context.hasTrigger(signature, JProlTriggerType.TRIGGER_RETRACT)) {
        context.notifyTriggersForSignature(signature, item.getHead(),
            JProlTriggerType.TRIGGER_RETRACT);
      }
      return true;
    }
    return false;
  }

  private TermStruct clauseHead(final TermStruct clause) {
    if (!clause.isClause()) {
      return clause;
    }
    final Term head = clause.getArgumentAt(0).tryGround();
    ProlAssertions.assertStruct(head);
    return (TermStruct) head;
  }

  private void bindRetracted(final InMemoryItem item, final TermStruct pattern) {
    final Term rawStored = pattern.isClause()
        ? (item.isBodyPresented()
        ? item.getClause()
        : newStruct(CLAUSE_FUNCTOR, item.getHead(), Terms.TRUE))
        : item.getHead();
    final Term stored = item.isFact() ? rawStored : rawStored.makeClone();
    if (!stored.unifyWith(pattern)) {
      throw new Error(
          "Detected unexpected state when found record can't be unify with search! Contact developer: " +
              pattern);
    }
  }

  @Override
  public boolean abolish(final JProlContext context, final String signature) {
    final String normalSignature = ProlUtils.normalizeSignature(signature);
    if (normalSignature == null) {
      throw new IllegalArgumentException("Wrong signature format '" + signature + '\'');
    }

    final boolean result = this.predicateTable.remove(normalSignature) != null;
    if (result) {
      this.clauseSetChanged(normalSignature);
    }

    if (result && context.hasTrigger(normalSignature, JProlTriggerType.TRIGGER_ABOLISH)) {
      context.notifyTriggersForSignature(normalSignature, null, JProlTriggerType.TRIGGER_ABOLISH);
    }
    return result;
  }

  private CachedClauseSet cachedClauseSet(final String uid, final List<InMemoryItem> list) {
    final int currentKbStamp = this.kbMutationStamp.get();
    final CachedClauseSet cached = this.clauseCache.get(uid);
    if (cached != null
        && cached.list == list
        && cached.epochCounter.get() == cached.builtEpoch
        && cached.items.length == list.size()) {
      cached.kbStamp = currentKbStamp;
      return cached;
    }
    final AtomicInteger epochCounter =
        this.clauseEpochs.computeIfAbsent(uid, key -> new AtomicInteger());
    final int observedEpoch = epochCounter.get();
    final InMemoryItem[] snapshot = list.toArray(FirstArgIndex.EMPTY_ITEMS);
    final CachedClauseSet built =
        new CachedClauseSet(list, epochCounter, observedEpoch, currentKbStamp, snapshot);
    if (epochCounter.get() == observedEpoch && list.size() == snapshot.length) {
      this.clauseCache.put(uid, built);
    }
    return built;
  }

  private void clauseSetChanged(final String signature) {
    this.kbMutationStamp.incrementAndGet();
    this.clauseEpochs.computeIfAbsent(signature, key -> new AtomicInteger()).incrementAndGet();
    this.clauseCache.remove(signature);
  }

  private static final class CachedClauseSet {
    final List<InMemoryItem> list;
    final AtomicInteger epochCounter;
    final int builtEpoch;
    final InMemoryItem[] items;
    private final AtomicInteger queryHits = new AtomicInteger();
    volatile int kbStamp;
    private volatile Term[] firstArgForms;
    private volatile FirstArgIndex index;

    private CachedClauseSet(
        final List<InMemoryItem> list,
        final AtomicInteger epochCounter,
        final int builtEpoch,
        final int kbStamp,
        final InMemoryItem[] items
    ) {
      this.list = list;
      this.epochCounter = epochCounter;
      this.builtEpoch = builtEpoch;
      this.kbStamp = kbStamp;
      this.items = items;
    }

    Term[] ensureFirstArgForms() {
      Term[] forms = this.firstArgForms;
      if (forms == null) {
        forms = FirstArgIndex.extractAllFirstArgForms(this.items);
        this.firstArgForms = forms;
      }
      return forms;
    }

    private FirstArgIndex tryGetOrBuildIndex() {
      FirstArgIndex built = this.index;
      if (built != null) {
        return built;
      }
      if (this.builtEpoch > 0 && this.queryHits.incrementAndGet() < 2) {
        return null;
      }
      built = FirstArgIndex.build(this.ensureFirstArgForms());
      this.index = built;
      return built;
    }

    CloseableIterator<TermStruct> openIterator(
        final IteratorType type,
        final TermStruct template
    ) {
      final InMemoryItem[] localItems = this.items;
      final int len = localItems.length;
      if (len == 0) {
        return InMemoryClauseIterator.EMPTY_CLAUSE_ITERATOR;
      }

      final TermStruct rule = InMemoryClauseIterator.asRule(template);
      final Term headPattern = rule == null ? template : rule.getArgumentAt(0);
      final Term bodyPattern = rule == null ? null : rule.getArgumentAt(1);
      final Term queryFirstArg = FirstArgIndex.extractFirstArgForm(headPattern);

      if (len >= FirstArgIndex.MIN_CLAUSES && FirstArgIndex.isIndexableForm(queryFirstArg)) {
        final FirstArgIndex idx = this.tryGetOrBuildIndex();
        if (idx != null) {
          final int[] primary = idx.bucketForForm(queryFirstArg);
          if (primary != null) {
            return this.openIndexed(
                type, template, headPattern, bodyPattern, primary, idx.wildcard());
          }
        }
      }

      return this.openLinear(type, template, headPattern, bodyPattern, queryFirstArg);
    }

    private CloseableIterator<TermStruct> openLinear(
        final IteratorType type,
        final TermStruct template,
        final Term headPattern,
        final Term bodyPattern,
        final Term queryFirstArg
    ) {
      final InMemoryItem[] localItems = this.items;
      final Term[] forms = this.builtEpoch == 0 || this.queryHits.get() >= 1
          ? this.ensureFirstArgForms()
          : this.firstArgForms;
      final int len = localItems.length;
      if (this.builtEpoch > 0 && forms == null) {
        this.queryHits.incrementAndGet();
      }

      if (type == IteratorType.ANY && bodyPattern == null) {
        int cursor = 0;
        while (cursor < len) {
          final int i = cursor++;
          final InMemoryItem candidate = localItems[i];
          final Term cArg = forms != null
              ? forms[i]
              : (queryFirstArg == null ? null :
              FirstArgIndex.extractFirstArgForm(candidate.getHead()));
          if (!FirstArgIndex.keysReject(cArg, queryFirstArg)
              && candidate.matches(headPattern)) {
            return new InMemoryClauseIterator(
                type, localItems, forms, template, headPattern, null, queryFirstArg, candidate,
                cursor);
          }
        }
        return InMemoryClauseIterator.EMPTY_CLAUSE_ITERATOR;
      }

      int cursor = 0;
      while (cursor < len) {
        final int i = cursor++;
        final InMemoryItem candidate = localItems[i];
        if (!InMemoryClauseIterator.acceptsType(type, candidate)) {
          continue;
        }
        final Term cArg = forms != null
            ? forms[i]
            :
            (queryFirstArg == null ? null : FirstArgIndex.extractFirstArgForm(candidate.getHead()));
        if (!FirstArgIndex.keysReject(cArg, queryFirstArg)
            && candidate.matches(headPattern)
            && InMemoryClauseIterator.matchesBody(candidate, bodyPattern)) {
          return new InMemoryClauseIterator(
              type, localItems, forms, template, headPattern, bodyPattern, queryFirstArg, candidate,
              cursor);
        }
      }
      return InMemoryClauseIterator.EMPTY_CLAUSE_ITERATOR;
    }

    private CloseableIterator<TermStruct> openIndexed(
        final IteratorType type,
        final TermStruct template,
        final Term headPattern,
        final Term bodyPattern,
        final int[] primary,
        final int[] wildcard
    ) {
      final int pLen = primary.length;
      final int wLen = wildcard.length;
      if (pLen == 0 && wLen == 0) {
        return InMemoryClauseIterator.EMPTY_CLAUSE_ITERATOR;
      }

      final InMemoryItem[] localItems = this.items;
      int pPos = 0;
      int wPos = 0;

      if (type == IteratorType.ANY && bodyPattern == null) {
        while (pPos < pLen || wPos < wLen) {
          final int idx;
          if (wPos >= wLen || (pPos < pLen && primary[pPos] < wildcard[wPos])) {
            idx = primary[pPos++];
          } else {
            idx = wildcard[wPos++];
          }
          final InMemoryItem candidate = localItems[idx];
          if (candidate.matches(headPattern)) {
            return new InMemoryClauseIterator(
                type, localItems, primary, wildcard, template, headPattern, null, candidate, pPos,
                wPos);
          }
        }
        return InMemoryClauseIterator.EMPTY_CLAUSE_ITERATOR;
      }

      while (pPos < pLen || wPos < wLen) {
        final int idx;
        if (wPos >= wLen || (pPos < pLen && primary[pPos] < wildcard[wPos])) {
          idx = primary[pPos++];
        } else {
          idx = wildcard[wPos++];
        }
        final InMemoryItem candidate = localItems[idx];
        if (InMemoryClauseIterator.acceptsType(this.list == null ? IteratorType.ANY : type,
            candidate)
            && candidate.matches(headPattern)
            && InMemoryClauseIterator.matchesBody(candidate, bodyPattern)) {
          return new InMemoryClauseIterator(
              type, localItems, primary, wildcard, template, headPattern, bodyPattern, candidate,
              pPos, wPos);
        }
      }
      return InMemoryClauseIterator.EMPTY_CLAUSE_ITERATOR;
    }
  }
}
