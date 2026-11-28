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

import com.igormaznitsa.jprol.data.Term;
import com.igormaznitsa.jprol.data.TermStruct;
import com.igormaznitsa.jprol.data.Terms;
import com.igormaznitsa.jprol.kbase.IteratorType;
import com.igormaznitsa.jprol.kbase.inmemory.items.InMemoryItem;
import com.igormaznitsa.jprol.utils.CloseableIterator;
import java.util.List;
import java.util.NoSuchElementException;

/**
 * Walks clauses stored for one predicate in an in-memory knowledge base.
 */
public final class InMemoryClauseIterator implements CloseableIterator<TermStruct> {

  static final InMemoryClauseIterator EMPTY_CLAUSE_ITERATOR = new InMemoryClauseIterator();

  private final InMemoryItem[] items;
  private final Term[] firstArgForms;
  private final int[] primaryIndices;
  private final int[] wildcardIndices;
  private final Term search;
  private final Term headPattern;
  private final Term bodyPattern;
  private final Term queryFirstArg;
  private final IteratorType type;
  private int primaryPos;
  private int wildcardPos;
  private InMemoryItem next;

  private InMemoryClauseIterator() {
    this.items = FirstArgIndex.EMPTY_ITEMS;
    this.firstArgForms = null;
    this.primaryIndices = null;
    this.wildcardIndices = null;
    this.search = Terms.FALSE;
    this.headPattern = Terms.FALSE;
    this.bodyPattern = null;
    this.queryFirstArg = null;
    this.type = IteratorType.ANY;
    this.next = null;
  }

  /**
   * Creates a new InMemoryClauseIterator.
   *
   * @param type   associativity to drop
   * @param list   list to walk
   * @param search the search
   */
  public InMemoryClauseIterator(
      final IteratorType type,
      final List<InMemoryItem> list,
      final TermStruct search
  ) {
    this(type, list.toArray(FirstArgIndex.EMPTY_ITEMS), null, search);
  }

  /**
   * Creates a new InMemoryClauseIterator.
   *
   * @param type associativity to drop
   * @param list list to walk
   * @param search the search
   */
  public InMemoryClauseIterator(
      final IteratorType type,
      final List<InMemoryItem> list,
      final Term search
  ) {
    this(type, list.toArray(FirstArgIndex.EMPTY_ITEMS), null, search);
  }

  InMemoryClauseIterator(
      final IteratorType type,
      final InMemoryItem[] items,
      final Term[] firstArgForms,
      final Term search
  ) {
    this.items = items;
    this.firstArgForms = firstArgForms;
    this.primaryIndices = null;
    this.wildcardIndices = null;
    this.search = search;
    final TermStruct clause = asRule(search);
    this.headPattern = clause == null ? search : clause.getArgumentAt(0);
    this.bodyPattern = clause == null ? null : clause.getArgumentAt(1);
    this.queryFirstArg = FirstArgIndex.extractFirstArgForm(this.headPattern);
    this.type = type;
    this.next = this.findNextLinear();
  }

  InMemoryClauseIterator(
      final IteratorType type,
      final InMemoryItem[] items,
      final Term[] firstArgForms,
      final Term search,
      final Term headPattern,
      final Term bodyPattern,
      final Term queryFirstArg,
      final InMemoryItem firstMatch,
      final int nextCursor
  ) {
    this.items = items;
    this.firstArgForms = firstArgForms;
    this.primaryIndices = null;
    this.wildcardIndices = null;
    this.search = search;
    this.headPattern = headPattern;
    this.bodyPattern = bodyPattern;
    this.queryFirstArg = queryFirstArg;
    this.type = type;
    this.primaryPos = nextCursor;
    this.next = firstMatch;
  }

  InMemoryClauseIterator(
      final IteratorType type,
      final InMemoryItem[] items,
      final int[] primaryIndices,
      final int[] wildcardIndices,
      final Term search,
      final Term headPattern,
      final Term bodyPattern,
      final InMemoryItem firstMatch,
      final int primaryPos,
      final int wildcardPos
  ) {
    this.items = items;
    this.firstArgForms = null;
    this.primaryIndices = primaryIndices;
    this.wildcardIndices = wildcardIndices;
    this.search = search;
    this.headPattern = headPattern;
    this.bodyPattern = bodyPattern;
    this.queryFirstArg = null;
    this.type = type;
    this.primaryPos = primaryPos;
    this.wildcardPos = wildcardPos;
    this.next = firstMatch;
  }

  static TermStruct asRule(final Term query) {
    if (!(query instanceof TermStruct)) {
      return null;
    }
    final TermStruct struct = (TermStruct) query;
    return struct.isClause() && struct.getArity() == 2 ? struct : null;
  }

  static boolean matchesBody(final InMemoryItem item, final Term bodyPattern) {
    if (bodyPattern == null) {
      return true;
    }
    final Term storedBody = item.isBodyPresented()
        ? item.getClause().getArgumentAt(1)
        : Terms.TRUE;
    return storedBody.isUnifiableWith(bodyPattern);
  }

  static boolean acceptsType(final IteratorType type, final InMemoryItem item) {
    switch (type) {
      case ANY:
        return true;
      case FACTS:
        return item.isFact();
      case RULES:
        return item.isRule();
      default:
        throw new Error("Unexpected type: " + type);
    }
  }

  @Override
  public boolean hasNext() {
    return this.next != null;
  }

  /**
   * Head used to select clauses, or {@code null} when every clause of the predicate is
   * visited.
   *
   * @return the result
   */
  public Term getTemplate() {
    return this.search;
  }

  @Override
  public void close() {
  }

  private InMemoryItem findNext() {
    return this.primaryIndices != null ? this.findNextIndexed() : this.findNextLinear();
  }

  private InMemoryItem findNextLinear() {
    final InMemoryItem[] localItems = this.items;
    final int len = localItems.length;
    if (this.primaryPos >= len) {
      return null;
    }

    final Term qArg = this.queryFirstArg;
    final Term[] forms = this.firstArgForms;
    if (this.type == IteratorType.ANY && this.bodyPattern == null) {
      while (this.primaryPos < len) {
        final int idx = this.primaryPos++;
        final InMemoryItem candidate = localItems[idx];
        final Term cArg = forms != null
            ? forms[idx]
            : (qArg == null ? null : FirstArgIndex.extractFirstArgForm(candidate.getHead()));
        if (!FirstArgIndex.keysReject(cArg, qArg) && candidate.matches(this.headPattern)) {
          return candidate;
        }
      }
      return null;
    }

    while (this.primaryPos < len) {
      final int idx = this.primaryPos++;
      final InMemoryItem candidate = localItems[idx];
      if (!acceptsType(this.type, candidate)) {
        continue;
      }
      final Term cArg = forms != null
          ? forms[idx]
          : (qArg == null ? null : FirstArgIndex.extractFirstArgForm(candidate.getHead()));
      if (!FirstArgIndex.keysReject(cArg, qArg)
          && candidate.matches(this.headPattern)
          && matchesBody(candidate, this.bodyPattern)) {
        return candidate;
      }
    }
    return null;
  }

  private InMemoryItem findNextIndexed() {
    final int[] left = this.primaryIndices;
    final int[] right = this.wildcardIndices;
    final int leftLen = left.length;
    final int rightLen = right.length;
    final InMemoryItem[] localItems = this.items;

    if (this.type == IteratorType.ANY && this.bodyPattern == null) {
      while (this.primaryPos < leftLen || this.wildcardPos < rightLen) {
        final int itemIdx;
        if (this.wildcardPos >= rightLen
            || (this.primaryPos < leftLen && left[this.primaryPos] < right[this.wildcardPos])) {
          itemIdx = left[this.primaryPos++];
        } else {
          itemIdx = right[this.wildcardPos++];
        }
        final InMemoryItem candidate = localItems[itemIdx];
        if (candidate.matches(this.headPattern)) {
          return candidate;
        }
      }
      return null;
    }

    while (this.primaryPos < leftLen || this.wildcardPos < rightLen) {
      final int itemIdx;
      if (this.wildcardPos >= rightLen
          || (this.primaryPos < leftLen && left[this.primaryPos] < right[this.wildcardPos])) {
        itemIdx = left[this.primaryPos++];
      } else {
        itemIdx = right[this.wildcardPos++];
      }
      final InMemoryItem candidate = localItems[itemIdx];
      if (acceptsType(this.type, candidate)
          && candidate.matches(this.headPattern)
          && matchesBody(candidate, this.bodyPattern)) {
        return candidate;
      }
    }
    return null;
  }

  InMemoryItem nextItem() {
    if (this.next == null) {
      throw new NoSuchElementException();
    }
    final InMemoryItem result = this.next;
    this.next = this.findNext();
    return result;
  }

  @Override
  public TermStruct next() {
    final InMemoryItem item = this.nextItem();
    final TermStruct clause = item.getClause();
    return item.isFact() ? clause : (TermStruct) clause.makeClone();
  }

  @Override
  public void remove() {
    throw new UnsupportedOperationException("Removing not supported for clause iterator");
  }

  @Override
  public String toString() {
    return InMemoryClauseIterator.class.getSimpleName() + "{template=" + this.search + '}';
  }
}
