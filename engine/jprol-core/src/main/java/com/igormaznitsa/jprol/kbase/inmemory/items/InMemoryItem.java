package com.igormaznitsa.jprol.kbase.inmemory.items;

import static com.igormaznitsa.jprol.data.TermType.LIST;
import static com.igormaznitsa.jprol.data.TermType.STRUCT;
import static java.util.Objects.requireNonNull;

import com.igormaznitsa.jprol.data.Term;
import com.igormaznitsa.jprol.data.TermList;
import com.igormaznitsa.jprol.data.TermStruct;
import java.io.PrintWriter;
import java.util.Arrays;
import java.util.HashSet;
import java.util.Set;

/**
 * One stored clause, kept so a later goal can be matched against its head.
 */
public abstract class InMemoryItem {
  /**
   * Clause term as it was asserted.
   */
  protected final TermStruct clause;
  /**
   * Head term of the stored clause.
   */
  protected final Term head;
  /**
   * Whether the clause head is ground.
   */
  protected final boolean headGrounded;
  /**
   * Whether the stored clause has a body.
   */
  protected final boolean bodyPresented;

  InMemoryItem(final TermStruct clause) {
    this.clause = clause;

    if (clause.isClause()) {
      this.bodyPresented = true;
      this.head = clause.getArgumentAt(0);
    } else {
      this.bodyPresented = false;
      this.head = clause;
    }
    this.headGrounded = this.head.isGround();
  }

  /**
   * Wraps a clause in the item kind that can match its head.
   *
   * @param clause the clause
   * @return the result
   */
  public static InMemoryItem fromClause(final TermStruct clause) {
    warmSignatures(clause);
    final Term rhs = clause.isClause() ? clause.getArgumentAt(0) : clause;
    return hasDuplicateNamedVariables(rhs) ? new RhsItemComplex(clause) : new RhsItemSimple(clause);
  }

  private static void warmSignatures(final Term root) {
    if (!(root instanceof TermStruct)) {
      return;
    }
    Term[] stack = new Term[8];
    stack[0] = root;
    int top = 1;
    while (top > 0) {
      final Term current = stack[--top];
      if (current.getTermType() == LIST) {
        TermList list = (TermList) current;
        while (!list.isNullList()) {
          final Term itemHead = list.getHead();
          if (itemHead instanceof TermStruct) {
            if (top == stack.length) {
              stack = Arrays.copyOf(stack, stack.length << 1);
            }
            stack[top++] = itemHead;
          }
          final Term tail = list.getTail();
          if (tail.getTermType() != LIST) {
            if (tail instanceof TermStruct) {
              if (top == stack.length) {
                stack = Arrays.copyOf(stack, stack.length << 1);
              }
              stack[top++] = tail;
            }
            break;
          }
          list = (TermList) tail;
        }
      } else if (current.getTermType() == STRUCT) {
        final TermStruct struct = (TermStruct) current;
        struct.getSignature();
        final int arity = struct.getArity();
        if (arity > 0) {
          final int needed = top + arity;
          if (needed > stack.length) {
            stack = Arrays.copyOf(stack, Math.max(stack.length << 1, needed));
          }
          for (int i = arity - 1; i >= 0; i--) {
            final Term arg = struct.getArgumentAt(i);
            if (arg instanceof TermStruct) {
              stack[top++] = arg;
            }
          }
        }
      }
    }
  }

  private static boolean hasDuplicateNamedVariables(final Term root) {
    if (!root.canContainVariables()) {
      return false;
    }
    String[] smallSeen = null;
    int seenCount = 0;
    Set<String> overflowSeen = null;

    Term[] stack = new Term[8];
    stack[0] = root;
    int top = 1;

    while (top > 0) {
      final Term current = stack[--top];
      switch (current.getTermType()) {
        case VAR: {
          if (!current.isAnonymous()) {
            final String name = current.getText();
            if (overflowSeen != null) {
              if (!overflowSeen.add(name)) {
                return true;
              }
            } else {
              if (smallSeen == null) {
                smallSeen = new String[8];
                smallSeen[0] = name;
                seenCount = 1;
              } else {
                for (int i = 0; i < seenCount; i++) {
                  if (smallSeen[i].equals(name)) {
                    return true;
                  }
                }
                if (seenCount < smallSeen.length) {
                  smallSeen[seenCount++] = name;
                } else {
                  overflowSeen = new HashSet<>(16);
                  for (final String prev : smallSeen) {
                    overflowSeen.add(prev);
                  }
                  overflowSeen.add(name);
                }
              }
            }
          }
          break;
        }
        case LIST: {
          TermList list = (TermList) current;
          while (!list.isNullList()) {
            final Term itemHead = list.getHead();
            if (itemHead.canContainVariables()) {
              if (top == stack.length) {
                stack = Arrays.copyOf(stack, stack.length << 1);
              }
              stack[top++] = itemHead;
            }
            final Term tail = list.getTail();
            if (tail.getTermType() != LIST) {
              if (tail.canContainVariables()) {
                if (top == stack.length) {
                  stack = Arrays.copyOf(stack, stack.length << 1);
                }
                stack[top++] = tail;
              }
              break;
            }
            list = (TermList) tail;
          }
          break;
        }
        case STRUCT: {
          final TermStruct struct = (TermStruct) current;
          final int arity = struct.getArity();
          if (arity > 0) {
            final int needed = top + arity;
            if (needed > stack.length) {
              stack = Arrays.copyOf(stack, Math.max(stack.length << 1, needed));
            }
            for (int i = arity - 1; i >= 0; i--) {
              final Term arg = struct.getArgumentAt(i);
              if (arg.canContainVariables()) {
                stack[top++] = arg;
              }
            }
          }
          break;
        }
        default:
          break;
      }
    }
    return false;
  }

  /**
   * Whether the stored clause has a body.
   *
   * @return {@code true} when the condition holds
   */
  public boolean isBodyPresented() {
    return this.bodyPresented;
  }

  /**
   * Head of the stored clause. A fact's head is the fact itself.
   *
   * @return the result
   */
  public Term getHead() {
    return this.head;
  }

  /**
   * Clause as it was asserted.
   *
   * @return the result
   */
  public TermStruct getClause() {
    return this.clause;
  }

  /**
   * Whether the head matches the term on the right of a clause goal.
   *
   * @param rightHandSide term matched against the clause head
   * @return {@code true} when the condition holds
   */
  public abstract boolean matches(final Term rightHandSide);

  /**
   * Writes the clause and a terminating period.
   *
   * @param writer destination of the printed text
   */
  public void write(final PrintWriter writer) {
    requireNonNull(writer, "Writer must not be null")
        .write(String.format("%s.%n", this.clause.toSrcString()));
  }

  @Override
  public String toString() {
    return this.head.toString();
  }

  /**
   * Whether the clause is a fact with a ground head.
   *
   * @return {@code true} when the condition holds
   */
  public boolean isFact() {
    return !this.bodyPresented && this.headGrounded;
  }

  /**
   * Whether the clause is a rule, or a fact whose head is not ground.
   *
   * @return {@code true} when the condition holds
   */
  public boolean isRule() {
    return this.bodyPresented || !this.headGrounded;
  }
}
