package com.igormaznitsa.jprol.logic;

import static com.igormaznitsa.jprol.data.TermList.NULL_LIST;
import static com.igormaznitsa.jprol.data.Terms.FALSE;
import static com.igormaznitsa.jprol.data.Terms.TRUE;
import static com.igormaznitsa.jprol.data.Terms.newAtom;
import static com.igormaznitsa.jprol.data.Terms.newLong;
import static com.igormaznitsa.jprol.data.Terms.newStruct;
import static com.igormaznitsa.jprol.logic.JProlContext.VERSION_MAJOR;
import static com.igormaznitsa.jprol.logic.JProlContext.VERSION_MINOR;
import static com.igormaznitsa.jprol.logic.JProlContext.VERSION_PATCH;

import com.igormaznitsa.jprol.data.NumericTerm;
import com.igormaznitsa.jprol.data.SourcePosition;
import com.igormaznitsa.jprol.data.Term;
import com.igormaznitsa.jprol.data.TermType;
import com.igormaznitsa.jprol.data.Terms;
import com.igormaznitsa.jprol.utils.ProlUtils;
import java.nio.charset.StandardCharsets;
import java.util.List;
import java.util.Optional;
import java.util.function.Predicate;

/**
 * A flag readable with {@code current_prolog_flag/2}.
 */
public enum JProlSystemFlag {
  /**
   * Bitness of the Java VM.
   */
  ADDRESS_BITS(true, Terms.newAtom("address_bits", SourcePosition.UNKNOWN),
      Terms.newLong(ProlUtils.getJvmBitness(), SourcePosition.UNKNOWN), null,
      "Bitness of the Java VM."),
  /**
   * Allow definitions of predicates with same signatures which already presented in registered
   * libraries.
   */
  ALLOW_LIBRARY_SIGNATURE_CONFLICT(false, Terms.newAtom("allow_library_signarute_conflict"), FALSE,
      null,
      "Allow definitions of predicates with same signatures which already presented in registered libraries"),
  /**
   * OS name.
   */
  OS(true, Terms.newAtom("os"), Terms.newAtom(System.getProperty("os.name", "unknown")),
      null, "OS name."),
  /**
   * Identifier for the hardware and operating system JProl is running on.
   */
  ARCH(true, Terms.newAtom("arch"), Terms.newAtom(System.getProperty("os.arch", "unknown")),
      null, "Identifier for the hardware and operating system JProl is running on."),
  /**
   * If true, integer representation is bound by min_integer and max_integer.
   */
  BOUNDED(true, Terms.newAtom("bounded"), TRUE,
      null, "If true, integer representation is bound by min_integer and max_integer."),
  /**
   * Info about the dialect.
   */
  TRACE(false, Terms.newAtom("trace"), FALSE, null, "Turn on tracing of internal calls."),
  /**
   * Text encoding charset name.
   */
  DIALECT(true, Terms.newAtom("dialect"), Terms.newAtom("jprol"), null, "Info about the dialect."),
  /**
   * Text encoding charset name.
   */
  ENCODING(false, Terms.newAtom("encoding"), Terms.newAtom(StandardCharsets.UTF_8.name()),
      null, "Text encoding charset name"),
  /**
   * If true (default), the garbage collector is active. Added for compatibility with another
   * prolog systems.
   */
  GC(true, Terms.newAtom("gc"), FALSE,
      null,
      "If true (default), the garbage collector is active. Added for compatibility with another prolog systems."),
  /**
   * flag describing there is no maximum arity to compound terms.
   */
  MAX_ARITY(true, Terms.newAtom("max_arity"), Terms.newLong(Integer.MAX_VALUE),
      null, "flag describing there is no maximum arity to compound terms."),
  /**
   * Maximum integer value if integers are bounded.
   */
  MAX_INTEGER(true, Terms.newAtom("max_integer"), Terms.newLong(Long.MAX_VALUE),
      null, "Maximum integer value if integers are bounded."),
  /**
   * Minimum integer value if integers are bounded.
   */
  MIN_INTEGER(true, Terms.newAtom("min_integer"), Terms.newLong(Long.MIN_VALUE),
      null, "Minimum integer value if integers are bounded."),
  /**
   * Flags shows that knowledge base should be shared with child contexts.
   */
  SHARE_KNOWLEDGE_BASE(false, Terms.newAtom("share_knowledge_base"), FALSE,
      null, "Flags shows that knowledge base should be shared with child contexts."),
  /**
   * Number of physical CPUs or cores in the system.
   */
  CPU_COUNT(true, Terms.newAtom("cpu_count"),
      Terms.newLong(Runtime.getRuntime().availableProcessors()),
      null, "Number of physical CPUs or cores in the system."),
  /**
   * Max prove stack depth.
   */
  MAX_PROVE_STACK_DEPTH(false, Terms.newAtom("max_prove_stack_depth"), Terms.newLong(10_000L),
      x -> {
        final Term term = x.tryGround();
        if (term instanceof NumericTerm) {
          final int depth = term.toNumber().intValue();
          return depth > 0;
        } else {
          return false;
        }
      }, "Max prove stack depth."),
  /**
   * Behavior for unknown predicate.
   */
  UNKNOWN(false, Terms.newAtom("unknown"), UndefinedPredicateBehavior.ERROR.getTerm(),
      x -> {
        final Term term = x.tryGround();
        return UndefinedPredicateBehavior.find(term.getText()).isPresent();
      }, "Behavior for unknown predicate."),
  /**
   * Path to the user home folder.
   */
  HOME(true, Terms.newAtom("home"),
      Terms.newAtom(System.getProperty("user.home", ""), SourcePosition.UNKNOWN),
      null, "Path to the user home folder."),
  /**
   * If true then every library predicate will be verified for its arguments by internal
   * validator before call.
   */
  VERIFY(false, Terms.newAtom("verify", SourcePosition.UNKNOWN), TRUE,
      null,
      "If true then every library predicate will be verified for its arguments by internal validator before call."),
  /**
   * Version of the JProl engine.
   */
  VERSION_DATA(true, Terms.newAtom("version_data", SourcePosition.UNKNOWN),
      newStruct(
          newAtom("jprol", SourcePosition.UNKNOWN),
          newLong(VERSION_MAJOR, SourcePosition.UNKNOWN),
          newLong(VERSION_MINOR, SourcePosition.UNKNOWN),
          newLong(VERSION_PATCH, SourcePosition.UNKNOWN),
          NULL_LIST), null, "Version of the JProl engine."
  );

  /**
   * Flags in declaration order.
   */
  public static final List<JProlSystemFlag> VALUES =
      List.of(JProlSystemFlag.values());
  private final String reference;
  private final Term nameTerm;
  private final Term defaultValue;
  private final boolean readOnly;
  private final Predicate<Term> valueValidator;

  JProlSystemFlag(final boolean readOnly,
                  final Term name,
                  final Term defaultValue,
                  final Predicate<Term> valueValidator,
                  final String reference) {
    this.nameTerm = name;
    this.readOnly = readOnly;
    this.defaultValue = defaultValue;
    this.reference = reference;
    this.valueValidator = valueValidator == null ? (x -> true) : valueValidator;
  }

  /**
   * Flag named by the atom, or empty when the atom is not a flag name.
   *
   * @param term term to check or store
   * @return the value when present, otherwise empty
   */
  public static Optional<JProlSystemFlag> find(final Term term) {
    final Term thatTerm = term.tryGround();
    if (thatTerm.getTermType() != TermType.ATOM) {
      return Optional.empty();
    }
    return JProlSystemFlag.VALUES.stream().filter(x -> term.unifyWith(x.nameTerm))
        .findFirst();
  }

  /**
   * Check applied to a new value of this flag.
   *
   * @return the result
   */
  public Predicate<Term> getValueValidator() {
    return this.valueValidator;
  }

  /**
   * Short description of the flag.
   *
   * @return the result
   */
  public String getReference() {
    return this.reference;
  }

  /**
   * Flag name as it is written in Prolog.
   *
   * @return the result
   */
  public String asText() {
    return this.nameTerm.getText();
  }

  /**
   * Atom that names this flag.
   *
   * @return the result
   */
  public Term getNameTerm() {
    return this.nameTerm;
  }

  /**
   * Whether {@code set_prolog_flag/2} must reject a new value.
   *
   * @return {@code true} when the condition holds
   */
  public boolean isReadOnly() {
    return this.readOnly;
  }

  /**
   * Value of the flag on a new context.
   *
   * @return the result
   */
  public Term getDefaultValue() {
    return this.defaultValue;
  }
}
