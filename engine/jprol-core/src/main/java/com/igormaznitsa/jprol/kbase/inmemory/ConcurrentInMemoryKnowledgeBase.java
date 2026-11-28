package com.igormaznitsa.jprol.kbase.inmemory;

import com.igormaznitsa.jprol.kbase.KnowledgeBase;
import java.util.concurrent.ConcurrentHashMap;
import java.util.concurrent.CopyOnWriteArrayList;

/**
 * Knowledge base that can be shared by proofs on several threads.
 */
public final class ConcurrentInMemoryKnowledgeBase extends AbstractInMemoryKnowledgeBase {

  /**
   * Creates a shareable base. When {@code base} is given, copies its clauses and operators.
   *
   * @param baseId identity of the knowledge base
   */
  public ConcurrentInMemoryKnowledgeBase(final String baseId) {
    this(baseId, null);
  }

  /**
   * Creates a shareable base. When {@code base} is given, copies its clauses and operators.
   *
   * @param baseId identity of the knowledge base
   * @param base   base to copy, or {@code null} for an empty base
   */
  public ConcurrentInMemoryKnowledgeBase(
      final String baseId,
      final AbstractInMemoryKnowledgeBase base) {
    super(baseId, base, ConcurrentHashMap::new, ConcurrentHashMap::new, CopyOnWriteArrayList::new);
  }

  @Override
  public KnowledgeBase makeCopy() {
    return new ConcurrentInMemoryKnowledgeBase(this.knowledgeBaseId + "_copy", this);
  }

  @Override
  public boolean isConcurrent() {
    return true;
  }
}
