package com.igormaznitsa.jprol.jsr223;

import static com.igormaznitsa.jprol.jsr223.JProlScriptEngine.CONSOLE_IO_PROVIDER;
import static com.igormaznitsa.jprol.jsr223.JProlScriptEngineUtils.java2term;
import static java.lang.System.identityHashCode;
import static java.util.Objects.requireNonNull;

import com.igormaznitsa.jprol.data.Terms;
import com.igormaznitsa.jprol.kbase.KnowledgeBase;
import com.igormaznitsa.jprol.kbase.inmemory.ConcurrentInMemoryKnowledgeBase;
import com.igormaznitsa.jprol.libs.AbstractJProlLibrary;
import com.igormaznitsa.jprol.libs.JProlCoreLibrary;
import com.igormaznitsa.jprol.logic.JProlChoicePoint;
import com.igormaznitsa.jprol.logic.JProlContext;
import com.igormaznitsa.jprol.logic.JProlSystemFlag;
import com.igormaznitsa.jprol.logic.KeyValueTermStore;
import java.io.File;
import java.io.InputStreamReader;
import java.io.PrintWriter;
import java.io.Reader;
import java.io.Writer;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.concurrent.ConcurrentHashMap;
import java.util.concurrent.ExecutorService;
import java.util.concurrent.ForkJoinPool;
import java.util.concurrent.atomic.AtomicBoolean;
import java.util.concurrent.atomic.AtomicReference;
import java.util.function.Supplier;
import javax.script.Bindings;
import javax.script.ScriptContext;
import javax.script.SimpleBindings;

/**
 * {@link ScriptContext} implementation used by {@link JProlScriptEngine}. Attributes live in {@link javax.script.Bindings}
 * for {@link ScriptContext#GLOBAL_SCOPE} and {@link ScriptContext#ENGINE_SCOPE} only.
 * <p>
 * A {@linkplain JProlContext JProl interpreter} is created lazily per {@linkplain Thread thread} (see {@link #findOrMakeJProlContext()});
 * {@linkplain #gc()} can reclaim state for terminated threads. Replacing {@linkplain ScriptContext#GLOBAL_SCOPE global}
 * bindings changes shared factory defaults seen by new contexts.
 *
 * @since 3.0.0
 */
public class JProlScriptEngineContext
    implements Disposable, CanGC, ScriptContext, JProlBindingsConstants {

  static final List<AbstractJProlLibrary> BOOTSTRAP_LIBRARIES =
      List.of(
          new JProlCoreLibrary(),
          new JProlJsr223BootstrapLibrary()
      );
  private static final List<Integer> SCOPES = List.of(GLOBAL_SCOPE, ENGINE_SCOPE);
  private final AtomicReference<Writer> writer = new AtomicReference<>();
  private final AtomicReference<Reader> reader =
      new AtomicReference<>();
  private final AtomicReference<Writer> writerErr =
      new AtomicReference<>();
  private final AtomicBoolean disposed = new AtomicBoolean();
  private final JProlScriptEngineFactory factory;

  private final ClearableThreadLocal<Bindings> engineBindings =
      new ClearableThreadLocal<>(() -> new SimpleBindings(new ConcurrentHashMap<>()), Map::clear);
  private final AtomicReference<Bindings> globalBindingsRef = new AtomicReference<>();
  private final AtomicReference<KnowledgeBase> prolKnowledgeBase = new AtomicReference<>();
  private final ClearableThreadLocal<JProlContext> jprolContext =
      new ClearableThreadLocal<>(this::newInitedJProlContext, JProlContext::dispose);

  JProlScriptEngineContext(final JProlScriptEngineFactory factory) {
    this(factory, factory.getFactoryGlobalBindings());
  }

  JProlScriptEngineContext(final JProlScriptEngineFactory factory, final Bindings globalBindings) {
    this(factory, globalBindings,
        new InputStreamReader(System.in, StandardCharsets.UTF_8),
        new PrintWriter(System.out, false, StandardCharsets.UTF_8),
        new PrintWriter(System.err, false, StandardCharsets.UTF_8));
  }

  JProlScriptEngineContext(
      final JProlScriptEngineFactory factory,
      final Bindings globalBindings,
      final Reader reader,
      final Writer outWriter,
      final Writer errWriter
  ) {
    this.factory = factory;
    this.writer.set(outWriter);
    this.writerErr.set(errWriter);
    this.reader.set(reader);
    this.globalBindingsRef.set(globalBindings);

    this.prolKnowledgeBase.set(new ConcurrentInMemoryKnowledgeBase(
        "jprol-script-engine-context-" + System.identityHashCode(this)));
  }

  private static void checkName(final String name) {
    requireNonNull(name);
    if (name.isEmpty()) {
      throw new IllegalArgumentException("name cannot be empty");
    }
  }

  /**
   * Factory that created this context.
   *
   * @return factory that created this context
   */
  public JProlScriptEngineFactory getFactory() {
    return this.factory;
  }

  /**
   * Returns the current thread's {@link JProlContext} if it exists, without creating one.
   *
   * @return context or {@code null}
   */
  public JProlContext findJProlContext() {
    this.assertNotDisposed();
    return this.jprolContext.find();
  }

  /**
   * Returns the current thread's {@link JProlContext}, creating and initializing it on first use for this thread.
   *
   * @return context for the current thread
   */
  public JProlContext findOrMakeJProlContext() {
    this.assertNotDisposed();
    return this.jprolContext.get();
  }

  /**
   * Remove all thread local internal states.
   *
   * @param disposeProlContext if true then existing JProl context will be disposed
   */
  public void clear(final boolean disposeProlContext) {
    this.assertNotDisposed();

    final JProlContext context = this.jprolContext.remove();
    if (context != null && disposeProlContext) {
      context.dispose();
    }
    final Bindings currentBindings = this.engineBindings.remove();
    if (currentBindings != null) {
      currentBindings.clear();
    }
  }

  /**
   * {@inheritDoc}
   * <p>Runs {@linkplain ClearableThreadLocal#gc() gc} on internal thread-local stores.
   */
  @Override
  public void gc() {
    if (!this.disposed.get()) {
      this.jprolContext.gc();
      this.engineBindings.gc();
    }
  }

  /**
   * Knowledge base of the current thread's {@link JProlContext} (created if absent).
   *
   * @return knowledge base of the current thread's context
   */
  public KnowledgeBase getKnowledgeBase() {
    this.assertNotDisposed();
    return this.jprolContext.get().getKnowledgeBase();
  }

  private KnowledgeBase findKnowledgeBase() {
    final Bindings globalBindings = this.globalBindingsRef.get();
    KnowledgeBase result = globalBindings == null ? null :
        (KnowledgeBase) globalBindings.get(JPROL_GLOBAL_KNOWLEDGE_BASE);
    if (result == null) {
      result = this.prolKnowledgeBase.get();
    }
    return result;
  }

  @SuppressWarnings("unchecked")
  private JProlContext newInitedJProlContext() {
    final List<AbstractJProlLibrary> libraries =
        (List<AbstractJProlLibrary>) this.getAttribute(JPROL_LIBRARIES);
    final List<AbstractJProlLibrary> prolLibraries = new ArrayList<>(BOOTSTRAP_LIBRARIES);
    if (libraries != null) {
      prolLibraries.addAll(libraries);
    }

    final Bindings globalBindings = this.globalBindingsRef.get();

    final ExecutorService executorService = globalBindings == null ? null :
        (ExecutorService) globalBindings.get(JPROL_GLOBAL_EXECUTOR_SERVICE);

    final JProlGuardPredicate foundPredicateAllow =
        globalBindings == null ? null :
            (JProlGuardPredicate) globalBindings.get(JPROL_GLOBAL_GUARD_PREDICATE);
    final JProlGuardPredicate guardPredicate =
        foundPredicateAllow == null ? (a, b, c) -> true : foundPredicateAllow;

    final KeyValueTermStore globalVariableStore =
        (KeyValueTermStore) this.getAttribute(JPROL_VARIABLES_STORE);

    final Supplier<ExecutorService> executorServiceSupplier;
    if (executorService == null) {
      executorServiceSupplier = ForkJoinPool::commonPool;
    } else {
      executorServiceSupplier = () -> executorService;
    }

    final JProlContext result = new JProlContext(
        "jprol-jsr223-" + identityHashCode(this),
        new File(System.getProperty("user.home")),
        x -> this.findKnowledgeBase(),
        executorServiceSupplier,
        globalVariableStore,
        prolLibraries.toArray(AbstractJProlLibrary[]::new)
    ) {
      @Override
      public boolean isGuardPredicateAllowed(
          Class<? extends AbstractJProlLibrary> sourceLibrary,
          JProlChoicePoint choicePoint, String predicateIndicator) {
        return guardPredicate.isGuardedPredicateAllowed(sourceLibrary, choicePoint,
            predicateIndicator);
      }
    };
    result.addIoResourceProvider(CONSOLE_IO_PROVIDER);

    Object flagAttributes = this.getAttribute(JPROL_CONTEXT_FLAGS);
    if (flagAttributes != null) {
      if (flagAttributes instanceof Map) {
        final Map<String, Object> flags = (Map<String, Object>) flagAttributes;
        for (Map.Entry<String, Object> entry : flags.entrySet()) {
          final JProlSystemFlag systemFlag = JProlSystemFlag.find(Terms.newAtom(entry.getKey()))
              .orElseThrow(
                  () -> new IllegalArgumentException("Unknown system flag: " + entry.getKey()));
          result.setSystemFlag(systemFlag, java2term(entry.getValue()));
        }
      } else {
        throw new IllegalArgumentException("Expected Map<String,Object> for flags but found " +
            flagAttributes.getClass().getCanonicalName());
      }
    }

    return result;
  }

  protected void finalize() {
    this.dispose();
  }

  private void assertNotDisposed() {
    if (this.disposed.get()) {
      throw new IllegalStateException("Already closed context");
    }
  }

  @Override
  public void setBindings(final Bindings bindings, final int scope) {
    this.assertNotDisposed();
    switch (scope) {
      case ENGINE_SCOPE: {
        this.engineBindings.set(bindings);
      }
      break;
      case GLOBAL_SCOPE: {
        this.globalBindingsRef.set(bindings);
      }
      break;
      default:
        throw new IllegalArgumentException("Invalid scope value.");
    }
  }

  @Override
  public Bindings getBindings(final int scope) {
    this.assertNotDisposed();
    switch (scope) {
      case ENGINE_SCOPE:
        return this.engineBindings.get();
      case GLOBAL_SCOPE: {
        return this.globalBindingsRef.get();
      }
      default:
        throw new IllegalArgumentException("Invalid scope value.");
    }
  }

  @Override
  public void setAttribute(final String name, final Object value, final int scope) {
    checkName(name);
    this.getBindings(scope).put(name, value);
  }

  @Override
  public Object getAttribute(final String name, final int scope) {
    checkName(name);
    return this.getBindings(scope).get(name);
  }

  @Override
  public Object removeAttribute(final String name, final int scope) {
    checkName(name);
    return this.getBindings(scope).remove(name);
  }

  @Override
  public Object getAttribute(final String name) {
    checkName(name);
    final Bindings engine = this.getBindings(ENGINE_SCOPE);
    final Bindings global = this.getBindings(GLOBAL_SCOPE);
    if (engine.containsKey(name)) {
      return engine.get(name);
    }
    return global == null ? null : global.get(name);
  }

  @Override
  public int getAttributesScope(String name) {
    checkName(name);
    final Bindings engine = this.getBindings(ENGINE_SCOPE);
    final Bindings global = this.getBindings(GLOBAL_SCOPE);
    if (engine.containsKey(name)) {
      return ENGINE_SCOPE;
    }
    if (global != null && global.containsKey(name)) {
      return GLOBAL_SCOPE;
    }
    return -1;
  }

  @Override
  public Writer getWriter() {
    this.assertNotDisposed();
    return this.writer.get();
  }

  @Override
  public void setWriter(final Writer writer) {
    this.assertNotDisposed();
    this.writer.set(writer);
  }

  @Override
  public Writer getErrorWriter() {
    this.assertNotDisposed();
    return this.writerErr.get();
  }

  @Override
  public void setErrorWriter(final Writer writer) {
    this.assertNotDisposed();
    this.writerErr.set(writer);
  }

  @Override
  public Reader getReader() {
    this.assertNotDisposed();
    return this.reader.get();
  }

  @Override
  public void setReader(final Reader reader) {
    this.assertNotDisposed();
    this.reader.set(reader);
  }

  @Override
  public List<Integer> getScopes() {
    return SCOPES;
  }

  /**
   * {@inheritDoc}
   */
  @Override
  public boolean isDisposed() {
    return this.disposed.get();
  }

  /**
   * {@inheritDoc}
   * <p>Disposes thread-local {@link JProlContext} instances, clears engine bindings, and drops I/O references.
   */
  @Override
  public void dispose() {
    if (this.disposed.compareAndSet(false, true)) {
      this.engineBindings.removeAll();
      this.jprolContext.removeAll();
      this.writer.set(null);
      this.writerErr.set(null);
      this.reader.set(null);
      this.prolKnowledgeBase.set(null);
    }
  }

  /**
   * Removes and {@linkplain JProlContext#dispose() disposes} the current thread's {@link JProlContext} (if any), then
   * ensures a fresh context exists (see {@link #findOrMakeJProlContext()}).
   */
  public void reinitJProlContext() {
    this.assertNotDisposed();
    final JProlContext current = this.jprolContext.remove();
    if (current != null) {
      current.dispose();
    }
    this.findOrMakeJProlContext();
  }

  /**
   * Returns total number of context and binding options kept for different thread in internal stores.
   *
   * @return number of instances in internal stores
   */
  public int size() {
    this.assertNotDisposed();

    this.jprolContext.gc();
    this.engineBindings.gc();

    return this.jprolContext.size() + this.engineBindings.size();
  }
}
