package com.igormaznitsa.jprol.logic;

import com.igormaznitsa.jprol.annotations.JProlPredicate;
import com.igormaznitsa.jprol.data.Term;
import com.igormaznitsa.jprol.data.TermType;
import com.igormaznitsa.jprol.exceptions.ProlException;
import com.igormaznitsa.jprol.exceptions.ProlInstantiationErrorException;
import com.igormaznitsa.jprol.utils.ProlAssertions;
import java.util.Arrays;
import java.util.Map;
import java.util.Optional;
import java.util.function.Function;
import java.util.function.Predicate;
import java.util.stream.Collectors;

/**
 * Allowed modificators for validating parameters.
 *
 * @see JProlPredicate#validate()
 * @since 3.0.0
 */
public enum ValidateModificator {
  /**
   * At call time, the argument must be unbound.
   */
  UNBOUND("At call time, the argument must be unbound.",
      "--", Term::isUnground, s -> false,
      ProlAssertions::checkUnbound),
  /**
   * Argument is an output argument. It may or may not be bound at call-time. If the argument
   * is bound at call time, the goal behaves as if the argument were unbound, and then unified
   * with that term after the goal succeeds.
   */
  SOFT_UNBOUND(
      "Argument is an output argument. It may or may not be bound at call-time. If the argument is bound at call time, the goal behaves as if the argument were unbound, and then unified with that term after the goal succeeds.",
      "-", s -> true, s -> s.tryGround().getTermType() != TermType.VAR,
      s -> null),
  /**
   * At call time, the argument must be ground, i.e., the argument may not contain any
   * variables that are still unbound.
   */
  GROUND(
      "At call time, the argument must be ground, i.e., the argument may not contain any variables that are still unbound.",
      "++", Term::isGround,
      s -> true,
      ProlAssertions::checkGround),
  /**
   * At call time, the argument must be instantiated to a term satisfying some (informal) type
   * specification. The argument need not necessarily be ground.
   */
  SOFT_GROUND(
      "At call time, the argument must be instantiated to a term satisfying some (informal) type specification. The argument need not necessarily be ground.",
      "+", s -> s.tryGround().getTermType() != TermType.VAR,
      s -> true,
      ProlAssertions::checkNonVar),
  /**
   * At call time, the argument must be bound to a partial term (a term which may or may not be
   * ground) satisfying some (informal) type specification.
   */
  MAY_UNBOUND_OR_GROUND(
      "At call time, the argument must be bound to a partial term (a term which may or may not be ground) satisfying some (informal) type specification.",
      "?", s -> true,
      s -> s.tryGround().getTermType() != TermType.VAR,
      s -> null),
  /**
   * Argument is a meta-argument, for example a term that can be called as goal. This flag
   * implies +.
   */
  META_ARGUMENT(
      "Argument is a meta-argument, for example a term that can be called as goal. This flag implies +.",
      ":",
      s -> ProlAssertions.isCallableGrounded(s.tryGround()),
      s -> true,
      ProlAssertions::checkMeta),
  /**
   * Argument will not be further instantiated than it is at call-time.
   */
  INSTANTIATED("Argument will not be further instantiated than it is at call-time.",
      "@",
      s -> true,
      s -> s.tryGround().getTermType() != TermType.VAR,
      s -> {
        if (s.tryGround().getTermType() != TermType.VAR) {
          return null;
        } else {
          return new ProlInstantiationErrorException("Expected instantiated: " + s, s);
        }
      });

  /**
   * Modes keyed by the text used in a validation string.
   */
  public static final Map<String, ValidateModificator> MAPPED =
      Arrays.stream(ValidateModificator.values())
          .collect(Collectors.toMap(ValidateModificator::getText, x -> x));

  private final String text;
  private final Predicate<Term> checker;
  private final Predicate<Term> checkTypeAllowed;
  private final String description;
  private final Function<Term, ProlException> exceptionFunction;

  ValidateModificator(final String description, final String text, final Predicate<Term> checker,
                      final Predicate<Term> checkTypeAllowed,
                      final Function<Term, ProlException> exceptionFunction) {
    this.description = description;
    this.text = text;
    this.checker = checker;
    this.checkTypeAllowed = checkTypeAllowed;
    this.exceptionFunction = exceptionFunction;
  }

  /**
   * Mode named by the validation text, or empty when the text is not a mode.
   *
   * @param text atom text, numeric text, or validation text
   * @return the value when present, otherwise empty
   */
  public static Optional<ValidateModificator> find(final String text) {
    if (text == null) {
      return Optional.empty();
    }
    return Optional.ofNullable(MAPPED.get(text.trim()));
  }

  /**
   * Text used in a validation string, such as {@code +} or {@code ?}.
   *
   * @return the result
   */
  public String getText() {
    return this.text;
  }

  /**
   * What the mode requires at call time.
   *
   * @return the result
   */
  public String getDescription() {
    return this.description;
  }

  /**
   * Whether the term satisfies this mode.
   *
   * @param term term to check or store
   * @return {@code true} when the condition holds
   */
  public boolean test(final Term term) {
    return this.checker.test(term);
  }

  /**
   * Whether the type check should still run after the mode check.
   *
   * @param term term to check or store
   * @return {@code true} when the condition holds
   */
  public boolean isTypeCheckAllowed(final Term term) {
    return this.checkTypeAllowed.test(term);
  }

  /**
   * Prolog error for a term that fails this mode, or {@code null} when it passes.
   *
   * @param term term to check or store
   * @return the result
   */
  public ProlException findException(final Term term) {
    return this.exceptionFunction.apply(term);
  }

}
