package com.igormaznitsa.jprol.logic;

import static com.igormaznitsa.jprol.data.TermType.ATOM;
import static com.igormaznitsa.jprol.data.TermType.LIST;
import static com.igormaznitsa.jprol.data.TermType.VAR;

import com.igormaznitsa.jprol.data.NumericTerm;
import com.igormaznitsa.jprol.data.Term;
import com.igormaznitsa.jprol.data.TermLong;
import com.igormaznitsa.jprol.data.TermStruct;
import com.igormaznitsa.jprol.exceptions.ProlArgumentValidationException;
import com.igormaznitsa.jprol.exceptions.ProlException;
import com.igormaznitsa.jprol.utils.ProlAssertions;
import java.util.ArrayList;
import java.util.List;
import java.util.function.Predicate;
import java.util.stream.Collectors;

/**
 * Checks predicate arguments against the mode and type strings declared on a library
 * predicate.
 */
public final class AutoArgumentValidator {

  private static final Predicate<TermStruct> ANY = x -> true;

  private static final ModificatorArgument[] EMPTY_MODIFICATOR_ARGUMENT_ARRAY =
      new ModificatorArgument[0];

  private AutoArgumentValidator() {
  }

  static boolean isAcceptAll(final Predicate<TermStruct> validator) {
    return validator == null || validator == ANY;
  }

  /**
   * Parses validation strings such as {@code +atom,?list} into mode and type pairs.
   *
   * @param argumentsTypes validation strings, one allowed combination per entry
   * @return the result
   */
  public static List<List<ModificatorArgument>> parse(final String[] argumentsTypes) {
    final List<List<ModificatorArgument>> result = new ArrayList<>();
    for (final String s : argumentsTypes) {
      if (s != null) {
        final List<ModificatorArgument> current = new ArrayList<>();
        for (final String a : s.split(",")) {
          int index = 0;
          for (int i = 0; i < a.length(); i++) {
            if (Character.isAlphabetic(a.charAt(i))) {
              break;
            }
            index++;
          }
          final ValidateModificator modificator =
              ValidateModificator.find(a.substring(0, index).trim())
                  .orElseThrow(() -> new IllegalArgumentException("Unsupported modificator: " + a));
          final ValidateType argument = ValidateType.find(a.substring(index).trim())
              .orElseThrow(() -> new IllegalArgumentException("Unsupported argument type:" + a));
          current.add(new ModificatorArgument(modificator, argument));
        }
        result.add(current);
      }
    }
    return result;
  }

  /**
   * Builds the check applied to a goal of the given arity before the predicate runs.
   *
   * @param arity        number of arguments the goal must have
   * @param allArguments allowed mode and type combinations
   * @param assertMode   when true, a failing check throws instead of only rejecting the goal
   * @return the result
   */
  public static Predicate<TermStruct> makeFor(
      final int arity,
      final List<List<ModificatorArgument>> allArguments,
      final boolean assertMode) {
    if (arity == 0 || allArguments.isEmpty()) {
      return ANY;
    }
    final List<List<ModificatorArgument>> filtered =
        allArguments.stream().filter(x -> x.size() == arity).collect(Collectors.toList());
    if (filtered.isEmpty()) {
      return ANY;
    }

    final ModificatorArgument[][] rows = new ModificatorArgument[filtered.size()][];
    for (int r = 0; r < filtered.size(); r++) {
      final ModificatorArgument[] validatorRow =
          filtered.get(r).toArray(EMPTY_MODIFICATOR_ARGUMENT_ARRAY);
      if (isTautologyRow(validatorRow)) {
        return ANY;
      }
      rows[r] = validatorRow;
    }

    return new CompiledValidator(rows.length == 1 ? rows[0] : null, rows, assertMode);
  }

  private static boolean isTautologyRow(final ModificatorArgument[] row) {
    for (final ModificatorArgument arg : row) {
      if (!arg.alwaysAccepts) {
        return false;
      }
    }
    return true;
  }

  private static boolean matchesRow(final ModificatorArgument[] row, final TermStruct struct) {
    for (int i = 0; i < row.length; i++) {
      final ModificatorArgument spec = row[i];
      if (!spec.alwaysAccepts && !spec.test(struct.getArgumentAt(i))) {
        return false;
      }
    }
    return true;
  }

  static final class CompiledValidator implements Predicate<TermStruct> {

    private final ModificatorArgument[] singleRow;
    private final ModificatorArgument[][] rows;
    private final boolean assertMode;

    private CompiledValidator(
        final ModificatorArgument[] singleRow,
        final ModificatorArgument[][] rows,
        final boolean assertMode
    ) {
      this.singleRow = singleRow;
      this.rows = rows;
      this.assertMode = assertMode;
    }

    boolean validateStruct(final TermStruct struct) {
      final ModificatorArgument[] primary = this.singleRow;
      if (primary != null) {
        if (matchesRow(primary, struct)) {
          return true;
        }
        if (!this.assertMode) {
          return false;
        }
        for (int i = 0; i < primary.length; i++) {
          final ProlException exception = primary[i].findException(struct.getArgumentAt(i));
          if (exception != null) {
            throw exception;
          }
        }
        throw new ProlArgumentValidationException(
            "Detected inappropriate argument: " + struct.toSrcString());
      }

      for (final ModificatorArgument[] row : this.rows) {
        if (matchesRow(row, struct)) {
          return true;
        }
      }
      if (!this.assertMode) {
        return false;
      }
      throw new ProlArgumentValidationException(
          "There is not any pattern allows such call: " + struct.toSrcString());
    }

    @Override
    public boolean test(final TermStruct struct) {
      return this.validateStruct(struct);
    }
  }

  /**
   * One mode and type pair taken from a predicate validation string.
   */
  public static final class ModificatorArgument {
    private static final int FAST_GENERAL = 0;
    private static final int FAST_PLUS_EVALUABLE = 1;
    private static final int FAST_AT_EVALUABLE = 2;
    private static final int FAST_PLUS_INTEGER = 3;
    private static final int FAST_OPT_INTEGER = 4;
    private static final int FAST_PLUS_LIST = 5;
    private static final int FAST_OPT_LIST = 6;
    private static final int FAST_CALLABLE_REQUIRED = 7;
    private static final int FAST_PLUS_ATOM = 8;
    private static final int FAST_OPT_ATOM = 9;

    private final ValidateModificator modificator;
    private final ValidateType validateType;
    private final boolean alwaysAccepts;
    private final int fastKind;

    private ModificatorArgument(
        final ValidateModificator modificator,
        final ValidateType validateType
    ) {
      this.modificator = modificator;
      this.validateType = validateType;
      this.alwaysAccepts = validateType == ValidateType.TERM
          && (modificator == ValidateModificator.MAY_UNBOUND_OR_GROUND
          || modificator == ValidateModificator.INSTANTIATED
          || modificator == ValidateModificator.SOFT_UNBOUND);
      this.fastKind =
          this.alwaysAccepts ? FAST_GENERAL : resolveFastKind(modificator, validateType);
    }

    private static int resolveFastKind(
        final ValidateModificator mod,
        final ValidateType type
    ) {
      final boolean optBound = mod == ValidateModificator.MAY_UNBOUND_OR_GROUND
          || mod == ValidateModificator.INSTANTIATED
          || mod == ValidateModificator.SOFT_UNBOUND;
      if (mod == ValidateModificator.SOFT_GROUND) {
        switch (type) {
          case EVALUABLE:
            return FAST_PLUS_EVALUABLE;
          case INTEGER:
            return FAST_PLUS_INTEGER;
          case LIST:
            return FAST_PLUS_LIST;
          case CALLABLE:
          case GOAL:
            return FAST_CALLABLE_REQUIRED;
          case ATOM:
            return FAST_PLUS_ATOM;
          default:
            return FAST_GENERAL;
        }
      }
      if (optBound) {
        switch (type) {
          case EVALUABLE:
            return FAST_AT_EVALUABLE;
          case INTEGER:
            return FAST_OPT_INTEGER;
          case LIST:
            return FAST_OPT_LIST;
          case ATOM:
            return FAST_OPT_ATOM;
          default:
            return FAST_GENERAL;
        }
      }
      if (mod == ValidateModificator.META_ARGUMENT
          && (type == ValidateType.TERM || type == ValidateType.CALLABLE ||
          type == ValidateType.GOAL)) {
        return FAST_CALLABLE_REQUIRED;
      }
      return FAST_GENERAL;
    }

    /**
     * Mode required for the argument.
     *
     * @return the result
     */
    public ValidateModificator getModificator() {
      return this.modificator;
    }

    /**
     * Type required for the argument.
     *
     * @return the result
     */
    public ValidateType getArgType() {
      return this.validateType;
    }

    /**
     * Whether the term satisfies this mode and type.
     *
     * @param term term to check or store
     * @return {@code true} when the condition holds
     */
    public boolean test(final Term term) {
      if (this.alwaysAccepts) {
        return true;
      }
      switch (this.fastKind) {
        case FAST_PLUS_EVALUABLE: {
          final Term grounded = term.tryGround();
          return grounded.getTermType() != VAR && ProlAssertions.isEvaluableGrounded(grounded);
        }
        case FAST_AT_EVALUABLE: {
          final Term grounded = term.tryGround();
          return grounded.getTermType() == VAR || ProlAssertions.isEvaluableGrounded(grounded);
        }
        case FAST_PLUS_INTEGER:
          return term.tryGround() instanceof TermLong;
        case FAST_OPT_INTEGER: {
          final Term grounded = term.tryGround();
          return grounded.getTermType() == VAR || grounded instanceof TermLong;
        }
        case FAST_PLUS_LIST:
          return term.tryGround().getTermType() == LIST;
        case FAST_OPT_LIST: {
          final Term grounded = term.tryGround();
          return grounded.getTermType() == VAR || grounded.getTermType() == LIST;
        }
        case FAST_CALLABLE_REQUIRED:
          return ProlAssertions.isCallableGrounded(term.tryGround());
        case FAST_PLUS_ATOM: {
          final Term grounded = term.tryGround();
          return grounded.getTermType() == ATOM && !(grounded instanceof NumericTerm);
        }
        case FAST_OPT_ATOM: {
          final Term grounded = term.tryGround();
          return grounded.getTermType() == VAR
              || (grounded.getTermType() == ATOM && !(grounded instanceof NumericTerm));
        }
        default:
          return this.testGeneral(term);
      }
    }

    private boolean testGeneral(final Term term) {
      if (this.modificator == ValidateModificator.UNBOUND) {
        return term.isUnground();
      }

      final Term grounded = term.tryGround();
      switch (this.modificator) {
        case SOFT_GROUND:
          if (grounded.getTermType() == VAR) {
            return false;
          }
          break;
        case GROUND:
          if (!grounded.isGround()) {
            return false;
          }
          break;
        case META_ARGUMENT:
          if (!ProlAssertions.isCallableGrounded(grounded)) {
            return false;
          }
          break;
        case SOFT_UNBOUND:
        case MAY_UNBOUND_OR_GROUND:
        case INSTANTIATED:
          if (grounded.getTermType() == VAR) {
            return true;
          }
          break;
        default:
          if (!this.modificator.test(term)) {
            return false;
          }
          if (!this.modificator.isTypeCheckAllowed(term)) {
            return true;
          }
          break;
      }

      return this.validateType == ValidateType.TERM
          || this.validateType.testGrounded(term, grounded);
    }

    /**
     * Prolog error for a term that fails this mode and type, or {@code null} when it passes.
     *
     * @param term term to check or store
     * @return the result
     */
    public ProlException findException(final Term term) {
      final ProlException result = this.modificator.findException(term);
      if (result != null) {
        return result;
      }
      return this.validateType.findException(term);
    }
  }
}
