package com.igormaznitsa.jprol.kbase.inmemory;

import static com.igormaznitsa.jprol.data.TermType.ATOM;
import static com.igormaznitsa.jprol.data.TermType.LIST;
import static com.igormaznitsa.jprol.data.TermType.OPERATOR;
import static com.igormaznitsa.jprol.data.TermType.STRUCT;
import static com.igormaznitsa.jprol.data.TermType.VAR;

import com.igormaznitsa.jprol.data.NumericTerm;
import com.igormaznitsa.jprol.data.Term;
import com.igormaznitsa.jprol.data.TermDouble;
import com.igormaznitsa.jprol.data.TermLong;
import com.igormaznitsa.jprol.data.TermStruct;
import com.igormaznitsa.jprol.data.TermType;
import com.igormaznitsa.jprol.kbase.inmemory.items.InMemoryItem;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;

final class FirstArgIndex {

  static final int MIN_CLAUSES = 8;
  static final int[] EMPTY = new int[0];
  static final InMemoryItem[] EMPTY_ITEMS = new InMemoryItem[0];

  private final Map<String, int[]> atoms;
  private final Map<String, int[]> structs;
  private final Map<Long, int[]> longs;
  private final Map<Long, int[]> doubles;
  private final int[] lists;
  private final int[] nils;
  private final int[] wildcard;

  private FirstArgIndex(
      final Map<String, int[]> atoms,
      final Map<String, int[]> structs,
      final Map<Long, int[]> longs,
      final Map<Long, int[]> doubles,
      final int[] lists,
      final int[] nils,
      final int[] wildcard
  ) {
    this.atoms = atoms;
    this.structs = structs;
    this.longs = longs;
    this.doubles = doubles;
    this.lists = lists;
    this.nils = nils;
    this.wildcard = wildcard;
  }

  static Term extractFirstArgForm(final Term term) {
    if (!(term instanceof TermStruct)) {
      return null;
    }
    final TermStruct struct = (TermStruct) term;
    if (struct.getArity() == 0) {
      return null;
    }
    final Term formed = indexForm(struct.getArgumentAt(0));
    return formed.getTermType() == VAR ? null : formed;
  }

  static Term[] extractAllFirstArgForms(final InMemoryItem[] items) {
    final Term[] forms = new Term[items.length];
    for (int i = 0; i < items.length; i++) {
      forms[i] = extractFirstArgForm(items[i].getHead());
    }
    return forms;
  }

  static boolean isIndexableForm(final Term formed) {
    if (formed == null || formed.getTermType() == VAR) {
      return false;
    }
    if (formed instanceof NumericTerm) {
      return formed instanceof TermLong || formed instanceof TermDouble;
    }
    switch (formed.getTermType()) {
      case LIST:
      case STRUCT:
      case ATOM:
      case OPERATOR:
        return true;
      default:
        return false;
    }
  }

  static boolean keysReject(final Term clauseFirstArg, final Term queryFirstArg) {
    if (clauseFirstArg == null || queryFirstArg == null) {
      return false;
    }
    if (clauseFirstArg.getTermType() == VAR || queryFirstArg.getTermType() == VAR) {
      return false;
    }
    if (clauseFirstArg instanceof NumericTerm || queryFirstArg instanceof NumericTerm) {
      if (clauseFirstArg.getClass() != queryFirstArg.getClass()) {
        return true;
      }
      return ((NumericTerm) clauseFirstArg).compare((NumericTerm) queryFirstArg) != 0;
    }
    final TermType leftType = clauseFirstArg.getTermType();
    final TermType rightType = queryFirstArg.getTermType();
    if (leftType == LIST || rightType == LIST) {
      if (leftType != LIST || rightType != LIST) {
        return true;
      }
      return clauseFirstArg.isNullList() != queryFirstArg.isNullList();
    }
    if ((leftType == ATOM || leftType == OPERATOR)
        && (rightType == ATOM || rightType == OPERATOR)) {
      return !clauseFirstArg.getText().equals(queryFirstArg.getText());
    }
    if (leftType == STRUCT && rightType == STRUCT) {
      return !clauseFirstArg.getSignature().equals(queryFirstArg.getSignature());
    }
    return leftType != rightType;
  }

  static FirstArgIndex build(final Term[] firstArgForms) {
    final Accumulator accumulator = new Accumulator();
    for (int i = 0; i < firstArgForms.length; i++) {
      accumulator.add(firstArgForms[i], i);
    }
    return accumulator.toIndex();
  }

  private static int[] orEmpty(final int[] found) {
    return found == null ? EMPTY : found;
  }

  private static Term indexForm(final Term term) {
    final Term grounded = term.tryGround();
    if (grounded.getTermType() == STRUCT && ((TermStruct) grounded).getArity() == 0) {
      return ((TermStruct) grounded).getFunctor();
    }
    return grounded;
  }

  private static int[] toInts(final List<Integer> values) {
    if (values.isEmpty()) {
      return EMPTY;
    }
    final int[] result = new int[values.size()];
    for (int i = 0; i < result.length; i++) {
      result[i] = values.get(i);
    }
    return result;
  }

  int[] wildcard() {
    return this.wildcard;
  }

  int[] bucketForForm(final Term formed) {
    if (formed instanceof TermLong) {
      return orEmpty(this.longs.get(formed.toNumber().longValue()));
    }
    if (formed instanceof TermDouble) {
      return orEmpty(this.doubles.get(
          Double.doubleToLongBits(formed.toNumber().doubleValue())));
    }
    switch (formed.getTermType()) {
      case LIST:
        return formed.isNullList() ? this.nils : this.lists;
      case STRUCT:
        return orEmpty(this.structs.get(formed.getSignature()));
      case ATOM:
      case OPERATOR:
        return orEmpty(this.atoms.get(formed.getText()));
      default:
        return null;
    }
  }

  private static final class Accumulator {
    private final Map<String, List<Integer>> atoms = new HashMap<>();
    private final Map<String, List<Integer>> structs = new HashMap<>();
    private final Map<Long, List<Integer>> longs = new HashMap<>();
    private final Map<Long, List<Integer>> doubles = new HashMap<>();
    private final List<Integer> lists = new ArrayList<>();
    private final List<Integer> nils = new ArrayList<>();
    private final List<Integer> wildcard = new ArrayList<>();

    private static <K> Map<K, int[]> freeze(final Map<K, List<Integer>> source) {
      if (source.isEmpty()) {
        return Map.of();
      }
      final Map<K, int[]> frozen = new HashMap<>(source.size() * 2);
      for (final Map.Entry<K, List<Integer>> entry : source.entrySet()) {
        frozen.put(entry.getKey(), toInts(entry.getValue()));
      }
      return frozen;
    }

    private void add(final Term formed, final int position) {
      if (formed == null || formed.getTermType() == VAR) {
        this.wildcard.add(position);
        return;
      }
      if (formed instanceof TermLong) {
        this.addTo(this.longs, formed.toNumber().longValue(), position);
        return;
      }
      if (formed instanceof TermDouble) {
        this.addTo(
            this.doubles,
            Double.doubleToLongBits(formed.toNumber().doubleValue()),
            position);
        return;
      }
      switch (formed.getTermType()) {
        case LIST:
          (formed.isNullList() ? this.nils : this.lists).add(position);
          return;
        case STRUCT:
          this.addTo(this.structs, formed.getSignature(), position);
          return;
        case ATOM:
        case OPERATOR:
          this.addTo(this.atoms, formed.getText(), position);
          return;
        default:
          this.wildcard.add(position);
      }
    }

    private <K> void addTo(final Map<K, List<Integer>> buckets, final K key, final int position) {
      final List<Integer> existing = buckets.get(key);
      if (existing == null) {
        final List<Integer> created = new ArrayList<>();
        created.add(position);
        buckets.put(key, created);
      } else {
        existing.add(position);
      }
    }

    private FirstArgIndex toIndex() {
      return new FirstArgIndex(
          freeze(this.atoms),
          freeze(this.structs),
          freeze(this.longs),
          freeze(this.doubles),
          toInts(this.lists),
          toInts(this.nils),
          toInts(this.wildcard));
    }
  }
}
