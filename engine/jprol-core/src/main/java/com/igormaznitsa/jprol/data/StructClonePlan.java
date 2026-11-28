package com.igormaznitsa.jprol.data;

import static com.igormaznitsa.jprol.data.TermList.NULL_LIST;
import static com.igormaznitsa.jprol.data.TermType.LIST;
import static com.igormaznitsa.jprol.data.TermType.VAR;

import java.util.ArrayList;
import java.util.Arrays;
import java.util.IdentityHashMap;
import java.util.List;

final class StructClonePlan {

  static final StructClonePlan SEEN_ONCE = new StructClonePlan(null, null, null, null, 0);
  static final StructClonePlan DIRECT_SMALL = new StructClonePlan(null, null, null, null, 0);
  static final StructClonePlan UNCACHEABLE = new StructClonePlan(null, null, null, null, 0);

  private static final byte OP_CONST = 0;
  private static final byte OP_VAR = 1;
  private static final byte OP_ANON = 2;
  private static final byte OP_CONS = 3;
  private static final byte OP_STRUCT1 = 4;
  private static final byte OP_STRUCT2 = 5;
  private static final byte OP_STRUCT3 = 6;
  private static final byte OP_STRUCTN = 7;

  private static final TermVar[] EMPTY_VARS = new TermVar[0];
  private static final int[] EMPTY_INTS = new int[0];
  private static final Object[] EMPTY_OBJS = new Object[0];

  private final TermVar[] originalVars;
  private final byte[] ops;
  private final int[] varSlots;
  private final Object[] objOperands;
  private final int maxStack;

  private StructClonePlan(
      final TermVar[] originalVars,
      final byte[] ops,
      final int[] varSlots,
      final Object[] objOperands,
      final int maxStack
  ) {
    this.originalVars = originalVars;
    this.ops = ops;
    this.varSlots = varSlots;
    this.objOperands = objOperands;
    this.maxStack = maxStack;
  }

  static StructClonePlan compile(final TermStruct root) {
    final Compiler compiler = new Compiler();
    compiler.emitStruct(root);
    if (!compiler.valid) {
      return UNCACHEABLE;
    }
    if (!compiler.collapsedGroundCompound
        && compiler.opSize < 12
        && compiler.orderedVars.size() < 4) {
      return DIRECT_SMALL;
    }
    return compiler.build();
  }

  Term instantiate() {
    final byte[] instructions = this.ops;
    if (instructions.length == 1 && instructions[0] == OP_CONST) {
      return (Term) this.objOperands[0];
    }

    final TermVar[] orig = this.originalVars;
    final int varLen = orig.length;
    final TermVar[] freshVars;
    if (varLen == 0) {
      freshVars = EMPTY_VARS;
    } else {
      freshVars = new TermVar[varLen];
      for (int i = 0; i < varLen; i++) {
        final TermVar source = orig[i];
        if (source.getImmediateValue() != null) {
          return null;
        }
        freshVars[i] = new TermVar(source.getText(), source.getSourcePosition());
      }
    }

    final Term[] stack = new Term[this.maxStack];
    final int[] slots = this.varSlots;
    final Object[] objs = this.objOperands;
    int sp = 0;
    int slotIdx = 0;
    int objIdx = 0;

    for (final byte op : instructions) {
      switch (op) {
        case OP_CONST:
          stack[sp++] = (Term) objs[objIdx++];
          break;
        case OP_VAR:
          stack[sp++] = freshVars[slots[slotIdx++]];
          break;
        case OP_ANON:
          stack[sp++] = new TermVar((Term) null, (SourcePosition) objs[objIdx++]);
          break;
        case OP_CONS: {
          final Term tail = stack[--sp];
          final int headIdx = sp - 1;
          stack[headIdx] =
              new TermList(stack[headIdx], tail, (SourcePosition) objs[objIdx++]);
          break;
        }
        case OP_STRUCT1: {
          final TermStruct proto = (TermStruct) objs[objIdx++];
          final int top = sp - 1;
          stack[top] = new TermStruct(
              proto.functor,
              new Term[] {stack[top]},
              proto.getSourcePosition(),
              proto.getPredicateProcessor(),
              proto.peekSignature()
          );
          break;
        }
        case OP_STRUCT2: {
          final TermStruct proto = (TermStruct) objs[objIdx++];
          final Term arg1 = stack[--sp];
          final int top = sp - 1;
          stack[top] = new TermStruct(
              proto.functor,
              new Term[] {stack[top], arg1},
              proto.getSourcePosition(),
              proto.getPredicateProcessor(),
              proto.peekSignature()
          );
          break;
        }
        case OP_STRUCT3: {
          final TermStruct proto = (TermStruct) objs[objIdx++];
          final Term arg2 = stack[--sp];
          final Term arg1 = stack[--sp];
          final int top = sp - 1;
          stack[top] = new TermStruct(
              proto.functor,
              new Term[] {stack[top], arg1, arg2},
              proto.getSourcePosition(),
              proto.getPredicateProcessor(),
              proto.peekSignature()
          );
          break;
        }
        case OP_STRUCTN: {
          final TermStruct proto = (TermStruct) objs[objIdx++];
          final int arity = proto.arguments.length;
          sp -= arity;
          final Term[] evaluated = new Term[arity];
          for (int i = 0; i < arity; i++) {
            evaluated[i] = stack[sp + i];
          }
          stack[sp++] = new TermStruct(
              proto.functor,
              evaluated,
              proto.getSourcePosition(),
              proto.getPredicateProcessor(),
              proto.peekSignature()
          );
          break;
        }
        default:
          throw new AssertionError("Unexpected op: " + op);
      }
    }
    return stack[0];
  }

  private static final class Compiler {
    private static final int MAX_DEPTH = 512;

    private final List<TermVar> orderedVars = new ArrayList<>();
    private final IdentityHashMap<TermVar, Integer> slotMap = new IdentityHashMap<>();

    private byte[] ops = new byte[16];
    private int opSize;
    private int[] varSlots = new int[8];
    private int slotSize;
    private Object[] objs = new Object[8];
    private int objSize;

    private int curStack;
    private int maxStack;
    private int depth;
    private boolean valid = true;
    private boolean collapsedGroundCompound;

    private static boolean hasAnyVar(final Term term) {
      if (!term.canContainVariables()) {
        return false;
      }
      if (term.getTermType() == VAR) {
        return true;
      }
      if (term.getTermType() == LIST) {
        TermList cur = (TermList) term;
        while (!cur.isNullList()) {
          if (hasAnyVar(cur.getHead())) {
            return true;
          }
          final Term next = cur.arguments[1];
          if (next.getTermType() != LIST) {
            return hasAnyVar(next);
          }
          cur = (TermList) next;
        }
        return false;
      }
      if (term instanceof TermStruct) {
        for (final Term arg : ((TermStruct) term).arguments) {
          if (hasAnyVar(arg)) {
            return true;
          }
        }
      }
      return false;
    }

    StructClonePlan build() {
      return new StructClonePlan(
          this.orderedVars.isEmpty() ? EMPTY_VARS : this.orderedVars.toArray(EMPTY_VARS),
          Arrays.copyOf(this.ops, this.opSize),
          this.slotSize == 0 ? EMPTY_INTS : Arrays.copyOf(this.varSlots, this.slotSize),
          this.objSize == 0 ? EMPTY_OBJS : Arrays.copyOf(this.objs, this.objSize),
          this.maxStack
      );
    }

    private void pushOp(final byte op, final int stackDelta) {
      if (this.opSize == this.ops.length) {
        this.ops = Arrays.copyOf(this.ops, this.ops.length << 1);
      }
      this.ops[this.opSize++] = op;
      this.curStack += stackDelta;
      if (this.curStack > this.maxStack) {
        this.maxStack = this.curStack;
      }
    }

    private void pushSlot(final int slot) {
      if (this.slotSize == this.varSlots.length) {
        this.varSlots = Arrays.copyOf(this.varSlots, this.varSlots.length << 1);
      }
      this.varSlots[this.slotSize++] = slot;
    }

    private void pushObj(final Object obj) {
      if (this.objSize == this.objs.length) {
        this.objs = Arrays.copyOf(this.objs, this.objs.length << 1);
      }
      this.objs[this.objSize++] = obj;
    }

    private void emitConst(final Term constant) {
      this.pushOp(OP_CONST, 1);
      this.pushObj(constant);
    }

    private void emitTerm(final Term term) {
      if (!this.valid) {
        return;
      }
      switch (term.getTermType()) {
        case VAR:
          this.emitVar((TermVar) term);
          break;
        case LIST:
          this.emitList((TermList) term);
          break;
        case STRUCT:
          this.emitStruct((TermStruct) term);
          break;
        default:
          this.emitConst(term);
          break;
      }
    }

    private void emitVar(final TermVar var) {
      if (var.getImmediateValue() != null) {
        this.valid = false;
        return;
      }
      if (var.isAnonymous()) {
        this.pushOp(OP_ANON, 1);
        this.pushObj(var.getSourcePosition());
        return;
      }
      Integer slot = this.slotMap.get(var);
      if (slot == null) {
        slot = this.orderedVars.size();
        this.orderedVars.add(var);
        this.slotMap.put(var, slot);
      }
      this.pushOp(OP_VAR, 1);
      this.pushSlot(slot);
    }

    void emitStruct(final TermStruct struct) {
      if (struct.getClass() != TermStruct.class) {
        if (struct instanceof TermList) {
          this.emitList((TermList) struct);
        } else {
          this.valid = false;
        }
        return;
      }
      final int arity = struct.arguments.length;
      if (arity == 0) {
        this.emitConst(struct);
        return;
      }
      if (++this.depth > MAX_DEPTH) {
        this.depth--;
        this.valid = false;
        return;
      }
      try {
        final int savedOp = this.opSize;
        final int savedSlot = this.slotSize;
        final int savedObj = this.objSize;
        final int savedStack = this.curStack;

        boolean allConst = true;
        for (int i = 0; i < arity; i++) {
          final int childOpStart = this.opSize;
          this.emitTerm(struct.arguments[i]);
          if (!this.valid) {
            return;
          }
          if (this.opSize != childOpStart + 1 || this.ops[childOpStart] != OP_CONST) {
            allConst = false;
          }
        }

        if (allConst) {
          this.opSize = savedOp;
          this.slotSize = savedSlot;
          this.objSize = savedObj;
          this.curStack = savedStack;
          this.collapsedGroundCompound = true;
          this.emitConst(struct);
          return;
        }

        struct.getSignature();
        this.pushObj(struct);
        switch (arity) {
          case 1:
            this.pushOp(OP_STRUCT1, 0);
            break;
          case 2:
            this.pushOp(OP_STRUCT2, -1);
            break;
          case 3:
            this.pushOp(OP_STRUCT3, -2);
            break;
          default:
            this.pushOp(OP_STRUCTN, 1 - arity);
            break;
        }
      } finally {
        this.depth--;
      }
    }

    private void emitList(final TermList list) {
      if (list.isNullList()) {
        this.emitConst(NULL_LIST);
        return;
      }
      if (++this.depth > MAX_DEPTH) {
        this.depth--;
        this.valid = false;
        return;
      }
      try {
        TermList[] spine = new TermList[8];
        int count = 0;
        TermList cursor = list;
        final Term terminalTail;
        while (true) {
          if (count == spine.length) {
            spine = Arrays.copyOf(spine, count << 1);
          }
          spine[count++] = cursor;
          final Term rawTail = cursor.arguments[1];
          if (rawTail.getTermType() != LIST) {
            terminalTail = rawTail;
            break;
          }
          final TermList nextList = (TermList) rawTail;
          if (nextList.isNullList()) {
            terminalTail = NULL_LIST;
            break;
          }
          cursor = nextList;
        }

        int split = count;
        if (!hasAnyVar(terminalTail)) {
          while (split > 0 && !hasAnyVar(spine[split - 1].getHead())) {
            split--;
          }
        }
        if (split == 0) {
          this.collapsedGroundCompound = true;
          this.emitConst(list);
          return;
        }
        if (split < count) {
          this.collapsedGroundCompound = true;
        }

        for (int i = 0; i < split; i++) {
          this.emitTerm(spine[i].getHead());
          if (!this.valid) {
            return;
          }
        }

        if (split < count) {
          this.emitConst(spine[split]);
        } else if (terminalTail == NULL_LIST) {
          this.emitConst(NULL_LIST);
        } else {
          this.emitTerm(terminalTail);
          if (!this.valid) {
            return;
          }
        }

        for (int i = split - 1; i >= 0; i--) {
          this.pushObj(spine[i].getSourcePosition());
          this.pushOp(OP_CONS, -1);
        }
      } finally {
        this.depth--;
      }
    }
  }
}
