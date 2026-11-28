package com.igormaznitsa.jprol.jsr223;

import static java.lang.Double.parseDouble;
import static java.lang.Long.parseLong;
import static java.nio.charset.StandardCharsets.UTF_8;
import static java.util.Optional.empty;
import static java.util.Optional.of;

import com.igormaznitsa.jprol.libs.AbstractJProlLibrary;
import com.igormaznitsa.jprol.libs.JProlCoreLibrary;
import com.igormaznitsa.jprol.utils.ProlUtils;
import java.io.IOException;
import java.io.InputStream;
import java.io.InputStreamReader;
import java.io.Reader;
import java.io.UncheckedIOException;
import java.util.Arrays;
import java.util.List;
import java.util.Objects;
import java.util.Optional;
import java.util.Properties;
import java.util.regex.Pattern;
import java.util.stream.Collectors;
import java.util.stream.Stream;
import javax.script.Bindings;
import javax.script.ScriptContext;
import javax.script.ScriptEngine;
import javax.script.ScriptEngineFactory;
import javax.script.SimpleBindings;


/**
 * {@link ScriptEngineFactory} registered for JProl (JSR 223). Use {@link javax.script.ScriptEngineManager} to obtain engines
 * by name ({@code jprol}), MIME type ({@code application/jprol}, etc.), or file extension ({@code pl}, …).
 * <p>
 * {@link #getParameter(String)} supports {@link ScriptEngine} standard keys and {@code "THREADING"} with value
 * {@code "MULTITHREADED"} (see {@link JProlScriptEngine}).
 * <p>
 * Default {@linkplain #getFactoryGlobalBindings() factory global bindings} include {@link JProlCoreLibrary}; use
 * {@link #createScriptEngine(AbstractJProlLibrary...)} to add more libraries on a new engine.
 *
 * @since 3.0.0
 */
public class JProlScriptEngineFactory implements ScriptEngineFactory {

  private static final String VERSION_RESOURCE =
      "/com/igormaznitsa/jprol/jsr223/build-version.properties";
  private static final Pattern UNRESOLVED_PLACEHOLDER = Pattern.compile("\\$\\{[^}]+}");

  private static final String ENGINE_NAME = "JProl";
  private static final String ENGINE_VERSION = resolveEngineVersion();
  private static final String LANGUAGE_NAME = "Prolog";
  private static final String LANGUAGE_VERSION = "JProl";

  private static final List<String> EXTENSIONS = List.of("pl", "prl", "pro", "prolog");
  private static final List<String> MIME =
      List.of("text/x-prolog", "application/x-prolog", "application/jprol");
  private static final List<String> NAMES =
      List.of("jprol", "JPROL", "JProl", "jprol.prolog", "JProl.Prolog", "JPROL.PROLOG");

  private final Bindings factoryGlobalBindings = new SimpleBindings();

  /**
   * Registers default global bindings (including {@link JProlCoreLibrary} under {@value JProlScriptEngine#JPROL_LIBRARIES}).
   */
  public JProlScriptEngineFactory() {
    this.factoryGlobalBindings.put(JProlScriptEngine.JPROL_LIBRARIES,
        List.of(new JProlCoreLibrary()));
  }

  @Override
  public String getEngineName() {
    return ENGINE_NAME;
  }

  @Override
  public String getEngineVersion() {
    return ENGINE_VERSION;
  }

  private static String resolveEngineVersion() {
    return readStampedVersion().or(JProlScriptEngineFactory::readManifestVersion).orElse("unknown");
  }

  private static Optional<String> readStampedVersion() {
    final InputStream in = JProlScriptEngineFactory.class.getResourceAsStream(VERSION_RESOURCE);
    if (in == null) {
      return empty();
    }
    try (Reader reader = new InputStreamReader(in, UTF_8)) {
      final Properties properties = new Properties();
      properties.load(reader);
      return acceptVersion(properties.getProperty("version"));
    } catch (final IOException ex) {
      throw new UncheckedIOException("Can't read stamped build version", ex);
    }
  }

  private static Optional<String> readManifestVersion() {
    return acceptVersion(JProlScriptEngineFactory.class.getPackage().getImplementationVersion());
  }

  private static Optional<String> acceptVersion(final String raw) {
    if (raw == null) {
      return empty();
    }
    final String trimmed = raw.strip();
    if (trimmed.isEmpty() || UNRESOLVED_PLACEHOLDER.matcher(trimmed).find()) {
      return empty();
    }
    return of(trimmed);
  }

  @Override
  public List<String> getExtensions() {
    return EXTENSIONS;
  }

  @Override
  public List<String> getMimeTypes() {
    return MIME;
  }

  @Override
  public List<String> getNames() {
    return NAMES;
  }

  @Override
  public String getLanguageName() {
    return LANGUAGE_NAME;
  }

  @Override
  public String getLanguageVersion() {
    return LANGUAGE_VERSION;
  }

  /**
   * {@inheritDoc}
   * <p>Also supports {@code "THREADING"} returning {@code "MULTITHREADED"}.
   */
  @Override
  public Object getParameter(String key) {
    switch (key) {
      case ScriptEngine.ENGINE:
        return getEngineName();
      case ScriptEngine.ENGINE_VERSION:
        return getEngineVersion();
      case ScriptEngine.LANGUAGE:
        return getLanguageName();
      case ScriptEngine.LANGUAGE_VERSION:
        return getLanguageVersion();
      case ScriptEngine.NAME:
        return getNames().get(0);
      case "THREADING":
        return "MULTITHREADED";
      default:
        return null;
    }
  }

  @Override
  public String getMethodCallSyntax(final String obj, final String method, final String... args) {
    final StringBuilder buffer = new StringBuilder();
    if (obj != null) {
      buffer.append(obj).append(' ');
    }
    buffer.append('\'').append(ProlUtils.escapeSrc(method)).append("'(");
    String comma = "";
    for (final String arg : args) {
      buffer.append(comma);
      comma = ", ";
      try {
        parseLong(arg);
        buffer.append(arg);
      } catch (NumberFormatException ex) {
        try {
          parseDouble(arg);
          buffer.append(arg);
        } catch (NumberFormatException exx) {
          buffer.append('\'').append(ProlUtils.escapeSrc(arg)).append('\'');
        }
      }
    }
    buffer.append(").");
    return buffer.toString();
  }

  @Override
  public String getOutputStatement(final String toDisplay) {
    return "write('" + ProlUtils.escapeSrc(toDisplay) + "'), nl.";
  }

  @Override
  public String getProgram(final String... statements) {
    return Stream.of(statements)
        .filter(Objects::nonNull)
        .map(String::trim)
        .map(x -> {
          if (x.endsWith(".")) {
            return x.substring(0, x.length() - 1);
          } else {
            return x;
          }
        })
        .collect(Collectors.joining(", ", "?- ", "."));
  }

  /**
   * {@inheritDoc}
   * <p>Equivalent to {@link #createScriptEngine(List)} with an empty library list (factory default libraries still apply via bindings).
   */
  @Override
  public ScriptEngine getScriptEngine() {
    return this.createScriptEngine(List.of());
  }

  /**
   * Creates a {@link JProlScriptEngine} using this factory, optionally replacing the engine-scope
   * {@link JProlBindingsConstants#JPROL_LIBRARIES} entry with the given libraries (non-null entries only).
   *
   * @param libraries extra libraries; empty varargs leaves factory default from global bindings
   * @return the new script engine
   */
  public ScriptEngine createScriptEngine(final AbstractJProlLibrary... libraries) {
    return this.createScriptEngine(
        Arrays.stream(libraries).filter(Objects::nonNull).collect(Collectors.toList()));
  }

  /**
   * Creates a {@link JProlScriptEngine}; if {@code libraries} is non-null and non-empty, sets
   * {@link JProlBindingsConstants#JPROL_LIBRARIES} in {@link ScriptContext#ENGINE_SCOPE} to a copy of the list.
   *
   * @param libraries libraries copied into the engine scope when the list is non-empty
   * @return the new script engine
   */
  public ScriptEngine createScriptEngine(final List<AbstractJProlLibrary> libraries) {
    final JProlScriptEngine engine = new JProlScriptEngine(this);
    if (libraries != null && !libraries.isEmpty()) {
      engine.getBindings(ScriptContext.ENGINE_SCOPE)
          .put(JProlScriptEngine.JPROL_LIBRARIES, List.copyOf(libraries));
    }
    return engine;
  }

  /**
   * Bindings shared as {@linkplain ScriptContext#GLOBAL_SCOPE global scope} default for {@link JProlScriptEngineContext}
   * instances created by this factory (e.g. executor service, shared {@linkplain com.igormaznitsa.jprol.kbase.KnowledgeBase knowledge base}).
   *
   * @return bindings used as the global scope default
   */
  public Bindings getFactoryGlobalBindings() {
    return this.factoryGlobalBindings;
  }
}
