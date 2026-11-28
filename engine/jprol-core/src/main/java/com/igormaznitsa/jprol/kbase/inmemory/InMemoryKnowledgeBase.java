package com.igormaznitsa.jprol.kbase.inmemory;

import com.igormaznitsa.jprol.kbase.KnowledgeBase;
import java.util.ArrayList;
import java.util.HashMap;

/**
 * Knowledge base that must be used by one thread at a time.
 */
public final class InMemoryKnowledgeBase extends AbstractInMemoryKnowledgeBase {

  /**
   * Creates a single-thread base. When {@code base} is given, copies its clauses and
   * operators.
   *
   * @param baseId identity of the knowledge base
   */
  public InMemoryKnowledgeBase(final String baseId) {
    this(baseId, null);
  }

  /**
   * Creates a single-thread base. When {@code base} is given, copies its clauses and
   * operators.
   *
   * @param baseId identity of the knowledge base
   * @param base   base to copy, or {@code null} for an empty base
   */
  public InMemoryKnowledgeBase(
      final String baseId,
      final AbstractInMemoryKnowledgeBase base) {
    super(baseId, base, HashMap::new, HashMap::new, ArrayList::new);
  }

  @Override
  public KnowledgeBase makeCopy() {
    return new InMemoryKnowledgeBase(this.knowledgeBaseId + "_copy", this);
  }

  @Override
  public boolean isConcurrent() {
    return false;
  }
}
