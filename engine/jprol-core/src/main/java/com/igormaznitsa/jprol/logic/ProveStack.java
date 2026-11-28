package com.igormaznitsa.jprol.logic;

import com.igormaznitsa.jprol.data.Term;
import java.util.Arrays;
import java.util.function.BiConsumer;

final class ProveStack {

  private static final int INITIAL_CAPACITY = 8;

  private final BiConsumer<String, Term> unknownPredicateReporter = (signature, term) -> {
    final JProlChoicePoint entry = this.frames[0].choicePoint;
    entry.getContext().notifyAboutUndefinedPredicate(entry, signature, term);
  };
  private ProveStackFrame[] frames;
  private int size;

  ProveStack(final int maxDepth) {
    final int cap = maxDepth <= 0 ? 0 : Math.min(INITIAL_CAPACITY, maxDepth);
    this.frames = new ProveStackFrame[cap];
  }

  BiConsumer<String, Term> getUnknownPredicateReporter() {
    return this.unknownPredicateReporter;
  }

  boolean isEmpty() {
    return this.size == 0;
  }

  int size() {
    return this.size;
  }

  ProveStackFrame frameAt(final int index) {
    return this.frames[index];
  }

  void push(final JProlChoicePoint choicePoint) {
    final int maxDepth = choicePoint.getContext().getMaxProveStackDepth();
    if (this.size >= maxDepth) {
      throw new StackOverflowError("Detected prove stack overflow");
    }
    if (this.size == this.frames.length) {
      this.grow(maxDepth);
    }
    ProveStackFrame frame = this.frames[this.size];
    if (frame == null) {
      frame = new ProveStackFrame();
      this.frames[this.size] = frame;
    }
    frame.prepare(choicePoint);
    this.size++;
  }

  void replaceTopChoicePoint(final JProlChoicePoint replacement) {
    this.frames[this.size - 1].prepare(replacement);
  }

  void collapseParentWithTop(final JProlChoicePoint topChoicePoint) {
    final int topIndex = this.size - 1;
    this.frames[topIndex - 1].prepare(topChoicePoint);
    this.frames[topIndex].release();
    this.size = topIndex;
  }

  ProveStackFrame peek() {
    return this.frames[this.size - 1];
  }

  void drop() {
    this.size--;
    this.frames[this.size].release();
  }

  void clear() {
    while (this.size > 0) {
      this.size--;
      this.frames[this.size].release();
    }
  }

  private void grow(final int maxDepth) {
    final int doubled = Math.max(INITIAL_CAPACITY, this.frames.length << 1);
    final int next = Math.min(Math.max(0, maxDepth), doubled);
    this.frames = Arrays.copyOf(this.frames, Math.max(next, this.size + 1));
  }
}
