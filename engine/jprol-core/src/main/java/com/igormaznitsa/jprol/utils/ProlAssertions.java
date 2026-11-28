package com.igormaznitsa.jprol.utils;

import static com.igormaznitsa.jprol.data.TermType.ATOM;
import static com.igormaznitsa.jprol.data.TermType.LIST;
import static com.igormaznitsa.jprol.data.TermType.STRUCT;
import static com.igormaznitsa.jprol.data.TermType.VAR;

import com.igormaznitsa.jprol.data.CompoundTerm;
import com.igormaznitsa.jprol.data.NumericTerm;
import com.igormaznitsa.jprol.data.Term;
import com.igormaznitsa.jprol.data.TermDouble;
import com.igormaznitsa.jprol.data.TermList;
import com.igormaznitsa.jprol.data.TermLong;
import com.igormaznitsa.jprol.data.TermStruct;
import com.igormaznitsa.jprol.data.TermType;
import com.igormaznitsa.jprol.data.TermVar;
import com.igormaznitsa.jprol.exceptions.ProlDomainErrorException;
import com.igormaznitsa.jprol.exceptions.ProlException;
import com.igormaznitsa.jprol.exceptions.ProlInstantiationErrorException;
import com.igormaznitsa.jprol.exceptions.ProlRepresentationErrorException;
import com.igormaznitsa.jprol.exceptions.ProlTypeErrorException;
import com.igormaznitsa.jprol.logic.PredicateInvoker;
import com.igormaznitsa.prologparser.tokenizer.OpAssoc;

/**
 * Checks that a term has the shape an ISO built-in requires, and throws the matching Prolog
 * error when it does not.
 */
public final class ProlAssertions {
  private ProlAssertions() {
  }

  /**
   * Whether a ground term satisfies the callable check.
   *
   * @param grounded term already dereferenced to a ground value
   * @return {@code true} when the condition holds
   */
  public static boolean isCallableGrounded(final Term grounded) {
    final TermType type = grounded.getTermType();
    return type == STRUCT || (type == ATOM && !(grounded instanceof NumericTerm));
  }

  /**
   * Whether a ground term satisfies the evaluable check.
   *
   * @param grounded term already dereferenced to a ground value
   * @return {@code true} when the condition holds
   */
  public static boolean isEvaluableGrounded(final Term grounded) {
    if (grounded instanceof NumericTerm) {
      return true;
    }
    if (grounded.getTermType() == STRUCT && grounded instanceof TermStruct) {
      final PredicateInvoker processor = ((TermStruct) grounded).getPredicateProcessor();
      return processor != null && processor.isEvaluable();
    }
    return false;
  }

  /**
   * Whether a ground term satisfies the atom check.
   *
   * @param grounded term already dereferenced to a ground value
   * @return {@code true} when the condition holds
   */
  public static boolean isAtomGrounded(final Term grounded) {
    return grounded.getTermType() == ATOM && !(grounded instanceof NumericTerm);
  }

  /**
   * Whether a ground term satisfies the atomic check.
   *
   * @param grounded term already dereferenced to a ground value
   * @return {@code true} when the condition holds
   */
  public static boolean isAtomicGrounded(final Term grounded) {
    return grounded.getTermType() == ATOM || grounded.isNullList();
  }

  /**
   * Whether a ground term satisfies the name check.
   *
   * @param grounded term already dereferenced to a ground value
   * @return {@code true} when the condition holds
   */
  public static boolean isNameGrounded(final Term grounded) {
    return grounded.isGround() && (grounded.isNullList() || !(grounded instanceof CompoundTerm));
  }

  /**
   * Whether a ground term satisfies the arity check.
   *
   * @param grounded term already dereferenced to a ground value
   * @return {@code true} when the condition holds
   */
  public static boolean isArityGrounded(final Term grounded) {
    if (!(grounded instanceof TermLong)) {
      return false;
    }
    final long value = grounded.toNumber().longValue();
    return value >= 0L && value <= Integer.MAX_VALUE;
  }

  /**
   * Whether a ground term satisfies the prolog string check.
   *
   * @param grounded term already dereferenced to a ground value
   * @return {@code true} when the condition holds
   */
  public static boolean isPrologStringGrounded(final Term grounded) {
    if (!(grounded instanceof TermList)) {
      return false;
    }
    final TermList termList = (TermList) grounded;
    return termList.isNullList() || termList.doesContainOnlyCharCodes();
  }

  /**
   * Whether a ground term satisfies the format check.
   *
   * @param grounded term already dereferenced to a ground value
   * @return {@code true} when the condition holds
   */
  public static boolean isFormatGrounded(final Term grounded) {
    if (grounded.getTermType() == VAR) {
      return false;
    }
    return grounded.getTermType() == LIST
        || (grounded.getTermType() == ATOM && !(grounded instanceof NumericTerm))
        || isPrologStringGrounded(grounded);
  }

  /**
   * Whether a ground term satisfies the head check.
   *
   * @param grounded term already dereferenced to a ground value
   * @return {@code true} when the condition holds
   */
  public static boolean isHeadGrounded(final Term grounded) {
    switch (grounded.getTermType()) {
      case ATOM:
        return !(grounded instanceof NumericTerm);
      case STRUCT:
        return grounded instanceof TermStruct
            && ((TermStruct) grounded).getFunctor().getTermType() == ATOM;
      default:
        return false;
    }
  }

  /**
   * Whether a ground term satisfies the char code list check.
   *
   * @param grounded term already dereferenced to a ground value
   * @return {@code true} when the condition holds
   */
  public static boolean isCharCodeListGrounded(final Term grounded) {
    if (!(grounded instanceof TermList)) {
      return false;
    }
    TermList lst = (TermList) grounded;
    while (!lst.isNullList()) {
      final Term value = lst.getHead().tryGround();
      if (!(value instanceof TermLong) || (value.toNumber().intValue() & 0xFFFF0000) != 0) {
        return false;
      }
      final Term tail = lst.getTail().tryGround();
      if (tail instanceof TermList) {
        lst = (TermList) tail;
      } else {
        return tail.getTermType() == VAR;
      }
    }
    return true;
  }

  /**
   * Whether a ground term satisfies the char list check.
   *
   * @param grounded term already dereferenced to a ground value
   * @return {@code true} when the condition holds
   */
  public static boolean isCharListGrounded(final Term grounded) {
    if (!(grounded instanceof TermList)) {
      return false;
    }
    TermList lst = (TermList) grounded;
    while (!lst.isNullList()) {
      final Term value = lst.getHead().tryGround();
      if (value.getTermType() != ATOM
          || value instanceof NumericTerm
          || value.getText().length() != 1) {
        return false;
      }
      final Term tail = lst.getTail().tryGround();
      if (tail instanceof TermList) {
        lst = (TermList) tail;
      } else {
        return tail.getTermType() == VAR;
      }
    }
    return true;
  }

  /**
   * Whether a ground term satisfies the operator specifier check.
   *
   * @param grounded term already dereferenced to a ground value
   * @return {@code true} when the condition holds
   */
  public static boolean isOperatorSpecifierGrounded(final Term grounded) {
    return grounded.getTermType() == ATOM
        && !(grounded instanceof NumericTerm)
        && OpAssoc.findForName(grounded.getText()).isPresent();
  }

  /**
   * Whether a ground term satisfies the io mode check.
   *
   * @param grounded term already dereferenced to a ground value
   * @return {@code true} when the condition holds
   */
  public static boolean isIoModeGrounded(final Term grounded) {
    if (grounded.getTermType() != ATOM) {
      return false;
    }
    final String text = grounded.getText();
    return "read".equals(text) || "write".equals(text) || "append".equals(text);
  }

  /**
   * Whether a ground term satisfies the trigger event check.
   *
   * @param grounded term already dereferenced to a ground value
   * @return {@code true} when the condition holds
   */
  public static boolean isTriggerEventGrounded(final Term grounded) {
    if (grounded.getTermType() != ATOM) {
      return false;
    }
    final String value = grounded.getText();
    return "onassert".equals(value)
        || "onretract".equals(value)
        || "onassertretract".equals(value);
  }

  /**
   * Whether a ground term satisfies the indicator check.
   *
   * @param rawTerm  term before it is dereferenced
   * @param grounded term already dereferenced to a ground value
   * @return {@code true} when the condition holds
   */
  public static boolean isIndicatorGrounded(final Term rawTerm, final Term grounded) {
    final Term indicator = grounded instanceof TermStruct ? grounded : rawTerm;
    if (!(indicator instanceof TermStruct)) {
      return false;
    }
    final TermStruct struct = (TermStruct) indicator;
    if (struct.getArity() != 2 || !"/".equals(struct.getFunctor().getText())) {
      return false;
    }
    final Term left = struct.getArgumentAt(0).tryGround();
    final Term right = struct.getArgumentAt(1).tryGround();
    final boolean leftOk =
        (left.getTermType() == ATOM && left.getClass() == Term.class)
            || (left.getTermType() == STRUCT && ((TermStruct) left).getArity() == 0)
            || (left.getTermType() == VAR && !left.isGround());
    final boolean rightOk =
        (right.getTermType() == ATOM && right.getClass() == TermLong.class)
            || (right.getTermType() == VAR && !right.isGround());
    if (!leftOk || !rightOk) {
      return false;
    }
    if (right instanceof NumericTerm) {
      if (right instanceof TermDouble) {
        return false;
      }
      final long arity = right.toNumber().longValue();
      return arity >= 0L && arity <= Integer.MAX_VALUE;
    }
    return true;
  }

  /**
   * Prolog error when the term fails the meta check, or null when the check passes.
   *
   * @param term term to check or store
   * @return the result
   */
  public static ProlException checkMeta(final Term term) {
    Term that = term.tryGround();
    final boolean flag =
        (that.getTermType() == TermType.ATOM && !(that instanceof NumericTerm)) ||
            that.getTermType() == TermType.STRUCT;
    if (flag) {
      return null;
    } else {
      if (that.getTermType() == TermType.VAR) {
        return new ProlInstantiationErrorException("Expected instantiated: " + that, that);
      } else {
        return new ProlTypeErrorException("ground", that);
      }
    }
  }

  /**
   * Returns the term when it satisfies the meta check, and throws the Prolog error for that
   * check otherwise.
   *
   * @param term term to check or store
   * @return the term when it satisfies the meta check, and throws the Prolog error for that
   *     check otherwise
   */
  public static Term assertMeta(final Term term) {
    final ProlException exception = checkMeta(term);
    if (exception == null) {
      return term;
    }
    throw exception;
  }

  /**
   * Returns the term when it satisfies the non var check, and throws the Prolog error for that
   * check otherwise.
   *
   * @param term term to check or store
   * @return the term when it satisfies the non var check, and throws the Prolog error for that
   *     check otherwise
   */
  public static Term assertNonVar(final Term term) {
    final ProlException exception = checkNonVar(term);
    if (exception == null) {
      return term;
    }
    throw exception;
  }

  /**
   * Prolog error when the term fails the non var check, or null when the check passes.
   *
   * @param term term to check or store
   * @return the result
   */
  public static ProlException checkNonVar(final Term term) {
    if (term.tryGround().getTermType() == VAR) {
      return new ProlInstantiationErrorException("Expected non-var value", term);
    } else {
      return null;
    }
  }

  /**
   * Returns the term when it satisfies the ground check, and throws the Prolog error for that
   * check otherwise.
   *
   * @param term term to check or store
   * @return the term when it satisfies the ground check, and throws the Prolog error for that
   *     check otherwise
   */
  public static Term assertGround(final Term term) {
    final ProlException exception = checkGround(term);
    if (exception == null) {
      return term;
    }
    throw exception;
  }

  /**
   * Prolog error when the term fails the ground check, or null when the check passes.
   *
   * @param term term to check or store
   * @return the result
   */
  public static ProlException checkGround(final Term term) {
    if (term.isGround()) {
      return null;
    }
    return new ProlInstantiationErrorException("Expected ground value", term);
  }

  /**
   * Returns the term when it satisfies the unbound check, and throws the Prolog error for that
   * check otherwise.
   *
   * @param term term to check or store
   * @return the term when it satisfies the unbound check, and throws the Prolog error for that
   *     check otherwise
   */
  public static Term assertUnbound(final Term term) {
    final ProlException exception = checkUnbound(term);
    if (exception == null) {
      return term;
    }
    throw exception;
  }

  /**
   * Prolog error when the term fails the unbound check, or null when the check passes.
   *
   * @param term term to check or store
   * @return the result
   */
  public static ProlException checkUnbound(final Term term) {
    if (term.isUnground()) {
      return null;
    }
    return new ProlTypeErrorException("var", "Unbound variable expected: " + term, term);
  }

  /**
   * Returns the term when it satisfies the struct check, and throws the Prolog error for that
   * check otherwise.
   *
   * @param term term to check or store
   * @return the term when it satisfies the struct check, and throws the Prolog error for that
   *     check otherwise
   */
  public static TermStruct assertStruct(final Term term) {
    final ProlException exception = checkStruct(term);
    if (exception != null) {
      throw exception;
    }
    return term.tryGround();
  }

  /**
   * Prolog error when the term fails the struct check, or null when the check passes.
   *
   * @param term term to check or store
   * @return the result
   */
  public static ProlException checkStruct(final Term term) {
    final Term that = term.tryGround();
    if (that.getTermType() != STRUCT) {
      return new ProlTypeErrorException("struct", "Expected struct: " + term, term);
    }
    return null;
  }

  /**
   * Returns the term when it satisfies the arity check, and throws the Prolog error for that
   * check otherwise.
   *
   * @param term term to check or store
   * @return the term when it satisfies the arity check, and throws the Prolog error for that
   *     check otherwise
   */
  public static TermLong assertArity(final Term term) {
    final ProlException exception = checkArity(term);
    if (exception != null) {
      throw exception;
    }
    return term.tryGround();
  }

  /**
   * Prolog error when the term fails the arity check, or null when the check passes.
   *
   * @param term term to check or store
   * @return the result
   */
  public static ProlException checkArity(final Term term) {
    final Term that = term.tryGround();
    if (that instanceof TermLong) {
      final long value = that.toNumber().longValue();
      if (value < 0) {
        return new ProlDomainErrorException("integer", "Expected zero or positive: " + term, term);
      }
      if (value > Integer.MAX_VALUE) {
        return new ProlDomainErrorException("integer", "Too big arity: " + term, term);
      }
      return null;
    } else {
      return new ProlTypeErrorException("integer", "Expected arity value: " + term, term);
    }
  }

  /**
   * Whether the term satisfies the atom check.
   *
   * @param t term to check
   * @return {@code true} when the condition holds
   */
  public static boolean isAtom(final Term t) {
    if (t == null) {
      return false;
    }
    final Term term = t.tryGround();
    final boolean result;
    if (term.getTermType() == TermType.ATOM) {
      result = !(term instanceof NumericTerm);
    } else {
      result = false;
    }
    return result;
  }

  /**
   * Prolog error when the term fails the format check, or null when the check passes.
   *
   * @param term term to check or store
   * @return the result
   */
  public static ProlException checkFormat(final Term term) {
    ProlException result = checkNonVar(term);
    if (result == null) {
      final Term ground = term.tryGround();
      if (ground.getTermType() != LIST
          && !(ground.getTermType() == ATOM && !(ground instanceof NumericTerm))
          && checkString(term) != null) {
        result = new ProlTypeErrorException("format",
            "Atom, string or list expected: " + term.toSrcString(), term);
      }
    }
    return result;
  }

  /**
   * Prolog error when the term fails the atom check, or null when the check passes.
   *
   * @param term term to check or store
   * @return the result
   */
  public static ProlException checkAtom(final Term term) {
    ProlException result = checkNonVar(term);
    if (result == null) {
      if (!isAtom(term)) {
        return new ProlTypeErrorException("atom", "Atom expected: " + term.toSrcString(), term);
      }
    }
    return result;
  }

  /**
   * Returns the term when it satisfies the atom check, and throws the Prolog error for that
   * check otherwise.
   *
   * @param term term to check or store
   * @return the term when it satisfies the atom check, and throws the Prolog error for that
   *     check otherwise
   */
  public static Term assertAtom(final Term term) {
    final ProlException exception = checkAtom(term);
    if (exception == null) {
      return term;
    }
    throw exception;
  }

  /**
   * Returns the term when it satisfies the atom or atom list check, and throws the Prolog
   * error for that check otherwise.
   *
   * @param term term to check or store
   * @return the term when it satisfies the atom or atom list check, and throws the Prolog
   *     error for that check otherwise
   */
  public static Term assertAtomOrAtomList(final Term term) {
    final ProlException exception = checkAtomOrAtomList(term);
    if (exception != null) {
      throw exception;
    }
    return term;
  }

  /**
   * Prolog error when the term fails the atom or atom list check, or null when the check
   * passes.
   *
   * @param term term to check or store
   * @return the result
   */
  public static ProlException checkAtomOrAtomList(final Term term) {
    final Term that = term.tryGround();
    boolean error = true;
    switch (that.getTermType()) {
      case ATOM: {
        if (!(that instanceof NumericTerm)) {
          error = false;
        }
      }
      break;
      case LIST: {
        TermList lst = (TermList) that;
        if (lst.isNullList()) {
          break;
        }

        error = false;
        while (true) {
          Term head = lst.getHead();
          if (head.getTermType() == VAR) {
            head = ((TermVar) head).getValue();
            if (head == null) {
              error = true;
              break;
            }
          }
          if (head.getTermType() != TermType.ATOM) {
            error = true;
            break;
          }

          final Term tail = lst.getTail();
          if (tail.isNullList()) {
            break;
          }
          if (tail.getTermType() == LIST) {
            lst = (TermList) tail;
          } else {
            error = true;
            break;
          }
        }
      }
      break;
    }
    if (error) {
      return new ProlInstantiationErrorException("Should be atom or atom list '" + that + '\'',
          that);
    }
    return null;
  }

  /**
   * Returns the term when it satisfies the atomic check, and throws the Prolog error for that
   * check otherwise.
   *
   * @param term term to check or store
   * @return the term when it satisfies the atomic check, and throws the Prolog error for that
   *     check otherwise
   */
  public static Term assertAtomic(final Term term) {
    final ProlException exception = checkAtomic(term);
    if (exception != null) {
      throw exception;
    }
    return term;
  }

  /**
   * Prolog error when the term fails the atomic check, or null when the check passes.
   *
   * @param term term to check or store
   * @return the result
   */
  public static ProlException checkAtomic(final Term term) {
    final Term t = term.tryGround();
    boolean errorType = false;
    switch (t.getTermType()) {
      case LIST: {
        errorType = !t.isNullList();
      }
      break;
      case ATOM: {
      }
      break;
      default: {
        errorType = true;
      }
      break;
    }

    if (errorType) {
      return new ProlTypeErrorException("atomic", "Atomic type expected: " + t, t);
    }
    return null;
  }

  /**
   * Returns the term when it satisfies the byte check, and throws the Prolog error for that
   * check otherwise.
   *
   * @param term term to check or store
   * @return the term when it satisfies the byte check, and throws the Prolog error for that
   *     check otherwise
   */
  public static TermLong assertByte(final Term term) {
    final ProlException exception = checkByte(term);
    if (exception != null) {
      throw exception;
    }
    return term.tryGround();
  }

  /**
   * Prolog error when the term fails the byte check, or null when the check passes.
   *
   * @param term term to check or store
   * @return the result
   */
  public static ProlException checkByte(final Term term) {
    final Term t = term.tryGround();
    boolean error = true;
    if (t instanceof TermLong) {
      final int value = t.toNumber().intValue();
      if ((value & 0xFF) == 0) {
        error = false;
      }
    }
    if (error) {
      return new ProlInstantiationErrorException("Should be byte '" + t + '\'', t);
    }
    return null;
  }

  /**
   * Returns the term when it satisfies the name check, and throws the Prolog error for that
   * check otherwise.
   *
   * @param term term to check or store
   * @return the term when it satisfies the name check, and throws the Prolog error for that
   *     check otherwise
   */
  public static Term assertName(final Term term) {
    final ProlException exception = checkName(term);
    if (exception != null) {
      throw exception;
    }
    return term;
  }

  /**
   * Prolog error when the term fails the name check, or null when the check passes.
   *
   * @param term term to check or store
   * @return the result
   */
  public static ProlException checkName(final Term term) {
    final Term that = term.tryGround();
    if (that.isGround() && (that.isNullList() || !(that instanceof CompoundTerm))) {
      return null;
    }
    return new ProlTypeErrorException("name", that);
  }

  /**
   * Returns the term when it satisfies the string check, and throws the Prolog error for that
   * check otherwise.
   *
   * @param term term to check or store
   * @return the term when it satisfies the string check, and throws the Prolog error for that
   *     check otherwise
   */
  public static TermList assertString(final Term term) {
    final ProlException exception = checkString(term);
    if (exception != null) {
      throw exception;
    }
    return term.tryGround();
  }

  /**
   * Prolog error when the term fails the string check, or null when the check passes.
   *
   * @param term term to check or store
   * @return the result
   */
  public static ProlException checkString(final Term term) {
    final Term that = term.tryGround();
    if (that.getTermType() == LIST) {
      final TermList termList = (TermList) that;
      if (termList.isNullList()) {
        return null;
      }
      if (!termList.doesContainOnlyCharCodes()) {
        return new ProlDomainErrorException("string",
            "List describing list must contain only char codes", term);
      }
      return null;
    } else {
      return new ProlTypeErrorException("list", "String must be a list of char codes", term);
    }
  }

  /**
   * Returns the term when it satisfies the body check, and throws the Prolog error for that
   * check otherwise.
   *
   * @param term term to check or store
   * @return the term when it satisfies the body check, and throws the Prolog error for that
   *     check otherwise
   */
  public static Term assertBody(final Term term) {
    final ProlException exception = checkBody(term);
    if (exception != null) {
      throw exception;
    }
    return term;
  }

  /**
   * Prolog error when the term fails the body check, or null when the check passes.
   *
   * @param term term to check or store
   * @return the result
   */
  public static ProlException checkBody(final Term term) {
    final Term that = term.tryGround();
    if ((that.getTermType() == TermType.ATOM && !(that instanceof NumericTerm)) ||
        that.getTermType() == TermType.STRUCT) {
      return null;
    } else {
      return new ProlTypeErrorException("body", "Expected body term: " + that, that);
    }
  }

  /**
   * Returns the term when it satisfies the callable check, and throws the Prolog error for
   * that check otherwise.
   *
   * @param term term to check or store
   * @return the term when it satisfies the callable check, and throws the Prolog error for
   *     that check otherwise
   */
  public static Term assertCallable(final Term term) {
    final ProlException exception = checkCallable(term);
    if (exception != null) {
      throw exception;
    }
    return term;
  }

  /**
   * Prolog error when the term fails the callable check, or null when the check passes.
   *
   * @param term term to check or store
   * @return the result
   */
  public static ProlException checkCallable(final Term term) {
    final Term t = term.tryGround();
    final boolean nonCallable;
    switch (t.getTermType()) {
      case STRUCT: {
        nonCallable = false;
      }
      break;
      case ATOM: {
        nonCallable = t instanceof NumericTerm;
      }
      break;
      case VAR: {
        Term value = t.tryGround();
        if (value.getTermType() == VAR) {
          return new ProlInstantiationErrorException("Expected instantiated callable: " + t, t);
        } else {
          return checkCallable(value);
        }
      }
      default:
        nonCallable = true;
        break;
    }
    if (nonCallable) {
      return new ProlTypeErrorException("callable", "Callable term expected: " + t, t);
    }
    return null;
  }

  /**
   * Returns the term when it satisfies the char check, and throws the Prolog error for that
   * check otherwise.
   *
   * @param term term to check or store
   * @return the term when it satisfies the char check, and throws the Prolog error for that
   *     check otherwise
   */
  public static Term assertChar(final Term term) {
    final ProlException exception = checkChar(term);
    if (exception != null) {
      throw exception;
    }
    return term;
  }

  /**
   * Prolog error when the term fails the char check, or null when the check passes.
   *
   * @param term term to check or store
   * @return the result
   */
  public static ProlException checkChar(final Term term) {
    final Term t = term.tryGround();
    final boolean error = t.getTermType() != TermType.ATOM
        || t instanceof NumericTerm
        || t.getText().length() != 1;
    if (error) {
      return new ProlTypeErrorException("'character' expected, found an atom: " + t, t);
    }
    return null;
  }

  /**
   * Returns the term when it satisfies the character code check, and throws the Prolog error
   * for that check otherwise.
   *
   * @param term term to check or store
   * @return the term when it satisfies the character code check, and throws the Prolog error
   *     for that check otherwise
   */
  public static Term assertCharacterCode(final Term term) {
    final ProlException exception = checkCharCode(term);
    if (exception != null) {
      throw exception;
    }
    return term;
  }

  /**
   * Prolog error when the term fails the char code check, or null when the check passes.
   *
   * @param term term to check or store
   * @return the result
   */
  public static ProlException checkCharCode(final Term term) {
    final Term t = term.tryGround();
    if (t instanceof TermLong) {
      final int value = t.toNumber().intValue();
      if ((value & 0xFFFF0000) != 0) {
        return new ProlRepresentationErrorException("character_code",
            "Incompatible character code: " + t, t);
      }
    } else {
      return new ProlTypeErrorException("character", "Char code expected: " + t, t);
    }
    return null;
  }

  /**
   * Returns the term when it satisfies the char code list check, and throws the Prolog error
   * for that check otherwise.
   *
   * @param term term to check or store
   * @return the term when it satisfies the char code list check, and throws the Prolog error
   *     for that check otherwise
   */
  public static TermList assertCharCodeList(final Term term) {
    final ProlException exception = checkCharCodeList(term);
    if (exception != null) {
      throw exception;
    }
    return term.tryGround();
  }

  /**
   * Prolog error when the term fails the char code list check, or null when the check passes.
   *
   * @param term term to check or store
   * @return the result
   */
  public static ProlException checkCharCodeList(final Term term) {
    final Term t = term.tryGround();
    int errorCode = 0;
    if (t.getTermType() == LIST) {
      TermList lst = (TermList) t;
      while (!lst.isNullList() && errorCode == 0) {
        final Term value = lst.getHead().tryGround();
        if (value.getTermType() == TermType.ATOM) {
          if (value instanceof TermLong) {
            if ((value.toNumber().intValue() & 0xFFFF0000) != 0) {
              errorCode = 2;
            }
          } else {
            errorCode = 2;
          }
        } else {
          errorCode = value.getTermType() == VAR ? 3 : 1;
        }
        final Term tail = lst.getTail().tryGround();
        if (tail.getTermType() == LIST) {
          lst = (TermList) tail;
        } else {
          errorCode = tail.getTermType() == VAR ? 0 : 1;
          break;
        }
      }
    } else if (t.getTermType() == VAR) {
      errorCode = 3;
    } else {
      errorCode = 1;
    }
    switch (errorCode) {
      case 1:
        return new ProlTypeErrorException("character_code_list",
            "Character code list expected: " + t, t);
      case 2:
        return new ProlRepresentationErrorException("character_code",
            "Incompatible character code in list: " + t, t);
      case 3:
        return new ProlInstantiationErrorException("Must be instantiated: " + t, t);
      default:
        return null;
    }
  }

  /**
   * Returns the term when it satisfies the char list check, and throws the Prolog error for
   * that check otherwise.
   *
   * @param term term to check or store
   * @return the term when it satisfies the char list check, and throws the Prolog error for
   *     that check otherwise
   */
  public static TermList assertCharList(final Term term) {
    final ProlException exception = checkCharList(term);
    if (exception != null) {
      throw exception;
    }
    return term.tryGround();
  }

  /**
   * Prolog error when the term fails the char list check, or null when the check passes.
   *
   * @param term term to check or store
   * @return the result
   */
  public static ProlException checkCharList(final Term term) {
    final Term t = term.tryGround();
    int errorCode = 0;
    if (t.getTermType() == VAR) {
      errorCode = 3;
    } else if (t.getTermType() == LIST) {
      TermList lst = (TermList) t;
      while (!lst.isNullList() && errorCode == 0) {
        final Term value = lst.getHead().tryGround();
        if (value.getTermType() == TermType.ATOM) {
          if (value instanceof NumericTerm) {
            errorCode = 1;
          } else {
            if (value.getText().length() != 1) {
              errorCode = 2;
            }
          }
        } else {
          errorCode = value.getTermType() == VAR ? 3 : 1;
        }
        final Term tail = lst.getTail().tryGround();
        if (tail.getTermType() == LIST) {
          lst = (TermList) tail;
        } else {
          errorCode = tail.getTermType() == VAR ? 0 : 1;
          break;
        }
      }
    } else {
      errorCode = 1;
    }
    switch (errorCode) {
      case 1:
        return new ProlTypeErrorException("character_list", "Character list expected: " + t, t);
      case 2:
        return new ProlRepresentationErrorException("character", "Character expected: " + t, t);
      case 3:
        return new ProlInstantiationErrorException("Must be instantiated: " + t, t);
      default:
        return null;
    }
  }

  /**
   * Returns the term when it satisfies the compound check, and throws the Prolog error for
   * that check otherwise.
   *
   * @param t term to check
   * @return the term when it satisfies the compound check, and throws the Prolog error for
   *     that check otherwise
   */
  public static Term assertCompound(final Term t) {
    final ProlException exception = checkCompound(t);
    if (exception != null) {
      throw exception;
    }
    return t;
  }

  /**
   * Prolog error when the term fails the compound check, or null when the check passes.
   *
   * @param t term to check
   * @return the result
   */
  public static ProlException checkCompound(final Term t) {
    final Term that = t.tryGround();
    switch (that.getTermType()) {
      case LIST:
      case STRUCT: {
        return null;
      }
      case VAR: {
        return new ProlInstantiationErrorException("Expected instantiated compound term: " + that,
            that);
      }
      default:
        return new ProlTypeErrorException("compound", "Expected compound: " + that, that);
    }
  }

  /**
   * Returns the term when it satisfies the evaluable check, and throws the Prolog error for
   * that check otherwise.
   *
   * @param t term to check
   * @return the term when it satisfies the evaluable check, and throws the Prolog error for
   *     that check otherwise
   */
  public static Term assertEvaluable(final Term t) {
    final ProlException exception = checkEvaluable(t);
    if (exception != null) {
      throw exception;
    }
    return t.tryGround();
  }

  /**
   * Prolog error when the term fails the evaluable check, or null when the check passes.
   *
   * @param term term to check or store
   * @return the result
   */
  public static ProlException checkEvaluable(final Term term) {
    final Term t = term.tryGround();
    boolean error = true;
    if (t instanceof NumericTerm) {
      error = false;
    } else {
      if (t.getTermType() == STRUCT) {
        final TermStruct struct = (TermStruct) t;
        final PredicateInvoker processor = struct.getPredicateProcessor();
        if (processor != null && processor.isEvaluable()) {
          error = false;
        }
      }
    }
    if (error) {
      return new ProlTypeErrorException("evaluable", "Expected evaluable: " + t, t);
    }
    return null;
  }

  /**
   * Returns the term when it satisfies the head check, and throws the Prolog error for that
   * check otherwise.
   *
   * @param t term to check
   * @return the term when it satisfies the head check, and throws the Prolog error for that
   *     check otherwise
   */
  public static Term assertHead(final Term t) {
    final ProlException exception = checkHead(t);
    if (exception != null) {
      throw exception;
    }
    return t;
  }

  /**
   * Prolog error when the term fails the head check, or null when the check passes.
   *
   * @param term term to check or store
   * @return the result
   */
  public static ProlException checkHead(final Term term) {
    final Term t = term.tryGround();
    boolean error = true;
    switch (t.getTermType()) {
      case ATOM: {
        if (!(t instanceof NumericTerm)) {
          error = false;
        }
      }
      break;
      case STRUCT: {
        final Term functor = ((TermStruct) t).getFunctor();
        if (functor.getTermType() == TermType.ATOM) {
          error = false;
        }
      }
      break;
      default:
        break;
    }
    if (error) {
      return new ProlTypeErrorException("Unexpected head: " + t, t);
    }
    return null;
  }

  /**
   * Requires the term to satisfy the in byte check, and throws the Prolog error for that check
   * otherwise.
   *
   * @param t term to check
   */
  public static void assertInByte(final Term t) {
    assertNonVar(t);
    boolean error = false;
    if (t instanceof TermLong) {
      final int val = t.toNumber().intValue();
      if (val == -1) {
        error = true;
      }
    } else {
      error = true;
    }
    if (error) {
      throw new ProlInstantiationErrorException("Should be byte or -1 '" + t + '\'', t);
    }
  }

  /**
   * Requires the term to satisfy the in character check, and throws the Prolog error for that
   * check otherwise.
   *
   * @param t term to check
   */
  public static void assertInCharacter(final Term t) {
    assertNonVar(t);
    boolean error = false;
    if (t.getTermType() == TermType.ATOM) {
      final String text = t.getText();
      if (text.length() != 1 && !"end_of_file".equals(text)) {
        error = true;
      }
    } else {
      error = true;
    }
    if (error) {
      throw new ProlInstantiationErrorException("Should be character code or -1 '" + t + '\'', t);
    }
  }

  /**
   * Requires the term to satisfy the in character code check, and throws the Prolog error for
   * that check otherwise.
   *
   * @param t term to check
   */
  public static void assertInCharacterCode(final Term t) {
    assertNonVar(t);
    boolean error = false;
    if (t instanceof TermLong) {
      final int val = t.toNumber().intValue();
      if ((val & 0xFFFF0000) != 0 && val != -1) {
        error = true;
      }
    } else {
      error = true;
    }
    if (error) {
      throw new ProlInstantiationErrorException("Should be character code or -1 '" + t + '\'', t);
    }
  }

  /**
   * Prolog error when the term fails the integer check, or null when the check passes.
   *
   * @param term term to check or store
   * @return the result
   */
  public static ProlException checkInteger(final Term term) {
    final Term that = term.tryGround();
    if (!(that instanceof TermLong)) {
      return new ProlTypeErrorException("integer", "Integer expected: " + that, that);
    }
    return null;
  }

  /**
   * Returns the term when it satisfies the integer check, and throws the Prolog error for that
   * check otherwise.
   *
   * @param t term to check
   * @return the term when it satisfies the integer check, and throws the Prolog error for that
   *     check otherwise
   */
  public static TermLong assertInteger(final Term t) {
    final ProlException exception = checkInteger(t);
    if (exception == null) {
      return t.tryGround();
    }
    throw exception;
  }

  /**
   * Prolog error when the term fails the float check, or null when the check passes.
   *
   * @param term term to check or store
   * @return the result
   */
  public static ProlException checkFloat(final Term term) {
    final Term that = term.tryGround();
    if (!(that instanceof TermDouble)) {
      return new ProlTypeErrorException("float", "Float expected: " + that, that);
    }
    return null;
  }

  /**
   * Returns the term when it satisfies the float check, and throws the Prolog error for that
   * check otherwise.
   *
   * @param t term to check
   * @return the term when it satisfies the float check, and throws the Prolog error for that
   *     check otherwise
   */
  public static TermDouble assertFloat(final Term t) {
    final ProlException exception = checkFloat(t);
    if (exception == null) {
      return t.tryGround();
    }
    throw exception;
  }

  /**
   * Prolog error when the term fails the number check, or null when the check passes.
   *
   * @param term term to check or store
   * @return the result
   */
  public static ProlException checkNumber(final Term term) {
    final Term that = term.tryGround();
    if (!(that instanceof NumericTerm)) {
      return new ProlTypeErrorException("number", "Numeric term expected: " + that, that);
    }
    return null;
  }

  /**
   * Returns the term when it satisfies the operator specifier check, and throws the Prolog
   * error for that check otherwise.
   *
   * @param term term to check or store
   * @return the term when it satisfies the operator specifier check, and throws the Prolog
   *     error for that check otherwise
   */
  public static Term assertOperatorSpecifier(final Term term) {
    final ProlException exception = checkOperatorSpecifier(term);
    if (exception != null) {
      throw exception;
    }
    return term;
  }

  /**
   * Prolog error when the term fails the operator specifier check, or null when the check
   * passes.
   *
   * @param term term to check or store
   * @return the result
   */
  public static ProlException checkOperatorSpecifier(final Term term) {
    final Term that = term.tryGround();
    boolean error;
    if (that.getTermType() == TermType.ATOM && !(that instanceof NumericTerm)) {
      final String text = that.getText();
      error = !OpAssoc.findForName(text).isPresent(); // don't change for Android API compatibility
    } else {
      error = true;
    }
    if (error) {
      return new ProlDomainErrorException(
          "Should be only [xfx,yfx,xfy,xf,fx,yf,fy] but '" + that + '\'', that);
    } else {
      return null;
    }

  }

  /**
   * Returns the term when it satisfies the number check, and throws the Prolog error for that
   * check otherwise.
   *
   * @param t term to check
   * @return the term when it satisfies the number check, and throws the Prolog error for that
   *     check otherwise
   */
  public static NumericTerm assertNumber(final Term t) {
    final ProlException exception = checkNumber(t);
    if (exception == null) {
      return t.tryGround();
    }
    throw exception;
  }

  /**
   * Returns the term when it satisfies the io mode check, and throws the Prolog error for that
   * check otherwise.
   *
   * @param term term to check or store
   * @return the term when it satisfies the io mode check, and throws the Prolog error for that
   *     check otherwise
   */
  public static Term assertIoMode(final Term term) {
    final ProlException exception = checkIoMode(term);
    if (exception != null) {
      throw exception;
    }
    return term;
  }

  /**
   * Prolog error when the term fails the io mode check, or null when the check passes.
   *
   * @param term term to check or store
   * @return the result
   */
  public static ProlException checkIoMode(final Term term) {
    final Term t = term.tryGround();
    boolean error = true;
    if (t.getTermType() == TermType.ATOM) {
      final String text = t.getText();
      if (text.equals("read") || text.equals("write") || text.equals("append")) {
        error = false;
      }
    }
    if (error) {
      return new ProlDomainErrorException("[read,write,append]", "Wrong io mode: " + t, t);
    }
    return null;
  }

  /**
   * Returns the term when it satisfies the goal check, and throws the Prolog error for that
   * check otherwise.
   *
   * @param t term to check
   * @return the term when it satisfies the goal check, and throws the Prolog error for that
   *     check otherwise
   */
  public static Term assertGoal(final Term t) {
    final ProlException exception = checkGoal(t);
    if (exception != null) {
      throw exception;
    }
    return t.tryGround();
  }

  /**
   * Prolog error when the term fails the goal check, or null when the check passes.
   *
   * @param term term to check or store
   * @return the result
   */
  public static ProlException checkGoal(final Term term) {
    final Term that = term.tryGround();
    if ((that.getTermType() == TermType.ATOM && !(that instanceof NumericTerm)) ||
        that.getTermType() == TermType.STRUCT) {
      return null;
    } else {
      return new ProlTypeErrorException("goal",
          "Expected term which can be called as a goal: " + that, that);
    }
  }

  /**
   * Returns the term when it satisfies the list check, and throws the Prolog error for that
   * check otherwise.
   *
   * @param t term to check
   * @return the term when it satisfies the list check, and throws the Prolog error for that
   *     check otherwise
   */
  public static TermList assertList(final Term t) {
    final ProlException exception = checkList(t);
    if (exception != null) {
      throw exception;
    }
    return t.tryGround();
  }

  /**
   * Prolog error when the term fails the list check, or null when the check passes.
   *
   * @param term term to check or store
   * @return the result
   */
  public static ProlException checkList(final Term term) {
    final Term t = term.tryGround();
    if (t.getTermType() != LIST) {
      return new ProlTypeErrorException("list", "List expected: " + t, t);
    }
    return null;
  }

  /**
   * Prolog error when the term fails the var check, or null when the check passes.
   *
   * @param t term to check
   * @return the result
   */
  public static ProlException checkVar(final Term t) {
    if (t.isUnground() && t.getTermType() != VAR) {
      return new ProlTypeErrorException("var", "Unbound variable expected: " + t, t);
    }
    return null;
  }

  /**
   * Returns the term when it satisfies the var check, and throws the Prolog error for that
   * check otherwise.
   *
   * @param t term to check
   * @return the term when it satisfies the var check, and throws the Prolog error for that
   *     check otherwise
   */
  public static TermVar assertVar(final Term t) {
    final ProlException exception = checkVar(t);
    if (exception != null) {
      throw exception;
    }
    return t.tryGround();
  }

  /**
   * Returns the term when it satisfies the indicator check, and throws the Prolog error for
   * that check otherwise.
   *
   * @param t term to check
   * @return the term when it satisfies the indicator check, and throws the Prolog error for
   *     that check otherwise
   */
  public static TermStruct assertIndicator(final Term t) {
    final ProlException prolException = checkIndicator(t);
    if (prolException == null) {
      return t.tryGround();
    }
    throw prolException;
  }

  /**
   * Prolog error when the term fails the indicator check, or null when the check passes.
   *
   * @param t term to check
   * @return the result
   */
  public static ProlException checkIndicator(final Term t) {
    final ProlException unbound = checkNonVar(t);
    if (unbound != null) {
      return unbound;
    }
    final Term resolved = t.tryGround();
    int errorCode = 1;
    if (resolved.getTermType() == STRUCT && resolved instanceof TermStruct) {
      final TermStruct struct = (TermStruct) resolved;
      if (struct.getArity() == 2 && "/".equals(struct.getFunctor().getText())) {
        final Term left = struct.getArgumentAt(0).tryGround();
        final Term right = struct.getArgumentAt(1).tryGround();

        final boolean leftOk =
            (left.getTermType() == TermType.ATOM && left.getClass() == Term.class)
                || (left.getTermType() == STRUCT && ((TermStruct) left).getArity() == 0)
                || (left.getTermType() == VAR && !left.isGround());

        final boolean rightOk =
            (right.getTermType() == TermType.ATOM && right.getClass() == TermLong.class)
                || (right.getTermType() == VAR && !right.isGround());

        if (leftOk && rightOk) {
          if (right instanceof NumericTerm) {
            if (right instanceof TermDouble || right.toNumber().longValue() < 0L) {
              errorCode = 2;
            } else if (right.toNumber().longValue() > Integer.MAX_VALUE) {
              errorCode = 3;
            } else {
              errorCode = 0;
            }
          } else {
            errorCode = 0;
          }
        }
      }
    }

    switch (errorCode) {
      case 1:
        return new ProlTypeErrorException("predicate_indicator",
            "Predicate indicator expected: " + t, t);
      case 2:
        return new ProlDomainErrorException("integer", "Predicate indicator expected: " + t, t);
      case 3:
        return new ProlRepresentationErrorException("max_arity", "Wrong arity: " + t, t);
    }

    return null;
  }

  /**
   * Returns the term when it satisfies the non empty list check, and throws the Prolog error
   * for that check otherwise.
   *
   * @param term term to check or store
   * @return the term when it satisfies the non empty list check, and throws the Prolog error
   *     for that check otherwise
   */
  public static Term assertNonEmptyList(final Term term) {
    final ProlException exception = checkNonEmptyList(term);
    if (exception != null) {
      throw exception;
    }
    return term;
  }

  /**
   * Prolog error when the term fails the non empty list check, or null when the check passes.
   *
   * @param term term to check or store
   * @return the result
   */
  public static ProlException checkNonEmptyList(final Term term) {
    final Term t = term.tryGround();
    if (t.getTermType() != LIST) {
      return new ProlTypeErrorException("list", "Expected list: " + t, t);
    } else {
      if (t.isNullList()) {
        return new ProlDomainErrorException("[]", "Expected non-empty list: " + t, t);
      }
    }
    return null;
  }

  /**
   * Prolog error when the term fails the trigger event check, or null when the check passes.
   *
   * @param term term to check or store
   * @return the result
   */
  @SuppressWarnings("SpellCheckingInspection")
  public static ProlException checkTriggerEvent(final Term term) {
    final Term t = term.tryGround();
    if (t.getTermType() != TermType.ATOM) {
      return new ProlInstantiationErrorException("Should be an atom '" + t + '\'', t);
    } else {
      final String value = t.getText();
      if (!"onassert".equals(value) && !"onretract".equals(value) &&
          !"onassertretract".equals(value)) {
        return new ProlDomainErrorException(
            "Should be a value from the list [onassert, onretract, onassertretract] '" + t + '\'',
            t);
      }
    }
    return null;
  }

  /**
   * Returns the term when it satisfies the trigger event check, and throws the Prolog error
   * for that check otherwise.
   *
   * @param term term to check or store
   * @return the term when it satisfies the trigger event check, and throws the Prolog error
   *     for that check otherwise
   */
  public Term assertTriggerEvent(final Term term) {
    final ProlException exception = checkTriggerEvent(term);
    if (exception != null) {
      throw exception;
    }
    return term;
  }
}
