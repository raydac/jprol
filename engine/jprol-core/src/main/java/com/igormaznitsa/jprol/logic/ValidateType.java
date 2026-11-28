package com.igormaznitsa.jprol.logic;

import com.igormaznitsa.jprol.annotations.JProlPredicate;
import com.igormaznitsa.jprol.data.NumericTerm;
import com.igormaznitsa.jprol.data.Term;
import com.igormaznitsa.jprol.data.TermDouble;
import com.igormaznitsa.jprol.data.TermLong;
import com.igormaznitsa.jprol.data.TermType;
import com.igormaznitsa.jprol.exceptions.ProlException;
import com.igormaznitsa.jprol.utils.ProlAssertions;
import java.util.Arrays;
import java.util.List;
import java.util.Locale;
import java.util.Optional;
import java.util.function.BiPredicate;
import java.util.function.Function;

/**
 * Allowed types for validating parameters.
 *
 * @see JProlPredicate#validate()
 * @since 3.0.0
 */
public enum ValidateType {
  /**
   * Argument type {@code term}.
   */
  TERM("term", (raw, grounded) -> true, s -> null),
  /**
   * Argument type {@code atom}.
   */
  ATOM("atom", (raw, grounded) -> ProlAssertions.isAtomGrounded(grounded),
      ProlAssertions::checkAtom),
  /**
   * Argument type {@code format}.
   */
  FORMAT("format", (raw, grounded) -> ProlAssertions.isFormatGrounded(grounded),
      ProlAssertions::checkFormat),
  /**
   * Argument type {@code name}.
   */
  NAME("name", (raw, grounded) -> ProlAssertions.isNameGrounded(grounded),
      ProlAssertions::checkName),
  /**
   * Argument type {@code arity}.
   */
  ARITY("arity", (raw, grounded) -> ProlAssertions.isArityGrounded(grounded),
      ProlAssertions::checkArity),
  /**
   * Argument type {@code atomic}.
   */
  ATOMIC("atomic", (raw, grounded) -> ProlAssertions.isAtomicGrounded(grounded),
      ProlAssertions::checkAtomic),
  /**
   * Argument type {@code char_list}.
   */
  CHAR_LIST("char_list", (raw, grounded) -> ProlAssertions.isCharListGrounded(grounded),
      ProlAssertions::checkCharList),
  /**
   * Argument type {@code code_list}.
   */
  CODE_LIST("code_list", (raw, grounded) -> ProlAssertions.isCharCodeListGrounded(grounded),
      ProlAssertions::checkCharCodeList),
  /**
   * Argument type {@code string}.
   */
  STRING("string", (raw, grounded) -> ProlAssertions.isPrologStringGrounded(grounded),
      ProlAssertions::checkString),
  /**
   * Argument type {@code float}.
   */
  FLOAT("float", (raw, grounded) -> grounded instanceof TermDouble, ProlAssertions::checkFloat),
  /**
   * Argument type {@code integer}.
   */
  INTEGER("integer", (raw, grounded) -> grounded instanceof TermLong, ProlAssertions::checkInteger),
  /**
   * Argument type {@code number}.
   */
  NUMBER("number", (raw, grounded) -> grounded instanceof NumericTerm, ProlAssertions::checkNumber),
  /**
   * Argument type {@code goal}.
   */
  GOAL("goal", (raw, grounded) -> ProlAssertions.isCallableGrounded(grounded),
      ProlAssertions::checkGoal),
  /**
   * Argument type {@code callable}.
   */
  CALLABLE("callable", (raw, grounded) -> ProlAssertions.isCallableGrounded(grounded),
      ProlAssertions::checkCallable),
  /**
   * Argument type {@code head}.
   */
  HEAD("head", (raw, grounded) -> ProlAssertions.isHeadGrounded(grounded),
      ProlAssertions::checkHead),
  /**
   * Argument type {@code body}.
   */
  BODY("body", (raw, grounded) -> ProlAssertions.isCallableGrounded(grounded),
      ProlAssertions::checkBody),
  /**
   * Argument type {@code evaluable}.
   */
  EVALUABLE("evaluable", (raw, grounded) -> ProlAssertions.isEvaluableGrounded(grounded),
      ProlAssertions::checkEvaluable),
  /**
   * Argument type {@code list}.
   */
  LIST("list", (raw, grounded) -> grounded.getTermType() == TermType.LIST,
      ProlAssertions::checkList),
  /**
   * Argument type {@code nonempty_list}.
   */
  NONEMPTY_LIST("nonempty_list",
      (raw, grounded) -> grounded.getTermType() == TermType.LIST && !grounded.isNullList(),
      ProlAssertions::checkNonEmptyList),
  /**
   * Argument type {@code char}.
   */
  CHAR("char",
      (raw, grounded) -> grounded.getTermType() == TermType.ATOM
          && !(grounded instanceof NumericTerm)
          && grounded.getText().length() == 1,
      ProlAssertions::checkChar),
  /**
   * Argument type {@code trigger_event}.
   */
  TRIGGER_EVENT("trigger_event",
      (raw, grounded) -> ProlAssertions.isTriggerEventGrounded(grounded),
      ProlAssertions::checkTriggerEvent),
  /**
   * Argument type {@code predicate_indicator}.
   */
  PREDICATE_INDICATOR("predicate_indicator", ProlAssertions::isIndicatorGrounded,
      ProlAssertions::checkIndicator),
  /**
   * Argument type {@code operator_specifier}.
   */
  OPERATOR_SPECIFIER("operator_specifier",
      (raw, grounded) -> ProlAssertions.isOperatorSpecifierGrounded(grounded),
      ProlAssertions::checkOperatorSpecifier),
  /**
   * Argument type {@code io_mode}.
   */
  IO_MODE("io_mode", (raw, grounded) -> ProlAssertions.isIoModeGrounded(grounded),
      ProlAssertions::checkIoMode),
  /**
   * Argument type {@code compound_term}.
   */
  COMPOUND_TERM("compound_term",
      (raw, grounded) ->
          grounded.getTermType() == TermType.LIST || grounded.getTermType() == TermType.STRUCT,
      ProlAssertions::checkCompound),
  /**
   * Argument type {@code compound}.
   */
  COMPOUND("compound",
      (raw, grounded) ->
          grounded.getTermType() == TermType.LIST || grounded.getTermType() == TermType.STRUCT,
      ProlAssertions::checkCompound),
  /**
   * Argument type {@code var}.
   */
  VAR("var", (raw, grounded) -> !(raw.isUnground() && raw.getTermType() != TermType.VAR),
      ProlAssertions::checkVar);

  private static final List<ValidateType> VALUES = Arrays.asList(ValidateType.values());
  private final String text;
  private final BiPredicate<Term, Term> groundedChecker;
  private final Function<Term, ProlException> exceptionFunction;

  ValidateType(
      final String text,
      final BiPredicate<Term, Term> groundedChecker,
      final Function<Term, ProlException> exceptionFunction
  ) {
    this.text = text;
    this.groundedChecker = groundedChecker;
    this.exceptionFunction = exceptionFunction;
  }

  /**
   * Type named by the validation text, or empty when the text is not a type.
   *
   * @param text atom text, numeric text, or validation text
   * @return the value when present, otherwise empty
   */
  public static Optional<ValidateType> find(final String text) {
    final String normalized = text.trim().toLowerCase(Locale.ROOT);
    return VALUES.stream().filter(x -> x.text.equals(normalized)).findFirst();
  }

  /**
   * Whether the term has this type.
   *
   * @param term term to check or store
   * @return {@code true} when the condition holds
   */
  public boolean test(final Term term) {
    return this.groundedChecker.test(term, term.tryGround());
  }

  boolean testGrounded(final Term rawTerm, final Term groundedTerm) {
    return this.groundedChecker.test(rawTerm, groundedTerm);
  }

  /**
   * Text used in a validation string, such as {@code atom}.
   *
   * @return the result
   */
  public String getText() {
    return this.text;
  }

  /**
   * Prolog error for a term that does not have this type, or {@code null} when it does.
   *
   * @param term term to check or store
   * @return the result
   */
  public ProlException findException(final Term term) {
    return this.exceptionFunction.apply(term);
  }
}
