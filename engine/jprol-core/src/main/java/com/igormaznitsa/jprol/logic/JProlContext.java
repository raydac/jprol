/*
 * Copyright 2014 Igor Maznitsa (http://www.igormaznitsa.com).
 *
 * Licensed under the Apache License, Version 2.0 (the "License");
 * you may not use this file except in compliance with the License.
 * You may obtain a copy of the License at
 *
 *      http://www.apache.org/licenses/LICENSE-2.0
 *
 * Unless required by applicable law or agreed to in writing, software
 * distributed under the License is distributed on an "AS IS" BASIS,
 * WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
 * See the License for the specific language governing permissions and
 * limitations under the License.
 */

package com.igormaznitsa.jprol.logic;

import static com.igormaznitsa.jprol.data.SourcePosition.UNKNOWN;
import static com.igormaznitsa.jprol.data.TermType.STRUCT;
import static com.igormaznitsa.jprol.data.Terms.FALSE;
import static com.igormaznitsa.jprol.data.Terms.newAtom;
import static com.igormaznitsa.jprol.data.Terms.newStruct;
import static com.igormaznitsa.jprol.logic.PredicateInvoker.NULL_INVOKER;
import static java.lang.Boolean.parseBoolean;
import static java.util.Collections.emptyList;
import static java.util.Collections.emptyMap;
import static java.util.Objects.requireNonNull;
import static java.util.stream.Collectors.toList;

import com.igormaznitsa.jprol.annotations.JProlConsultFile;
import com.igormaznitsa.jprol.annotations.JProlConsultResource;
import com.igormaznitsa.jprol.annotations.JProlConsultText;
import com.igormaznitsa.jprol.annotations.JProlConsultUrl;
import com.igormaznitsa.jprol.annotations.JProlPredicate;
import com.igormaznitsa.jprol.data.SourcePosition;
import com.igormaznitsa.jprol.data.Term;
import com.igormaznitsa.jprol.data.TermOperator;
import com.igormaznitsa.jprol.data.TermOperatorContainer;
import com.igormaznitsa.jprol.data.TermStruct;
import com.igormaznitsa.jprol.data.TermType;
import com.igormaznitsa.jprol.data.TermVar;
import com.igormaznitsa.jprol.data.Terms;
import com.igormaznitsa.jprol.exceptions.ProlAbortExecutionException;
import com.igormaznitsa.jprol.exceptions.ProlAbstractCatchableException;
import com.igormaznitsa.jprol.exceptions.ProlChoicePointInterruptedException;
import com.igormaznitsa.jprol.exceptions.ProlContextUncaughtException;
import com.igormaznitsa.jprol.exceptions.ProlDomainErrorException;
import com.igormaznitsa.jprol.exceptions.ProlException;
import com.igormaznitsa.jprol.exceptions.ProlExistenceErrorException;
import com.igormaznitsa.jprol.exceptions.ProlForkExecutionException;
import com.igormaznitsa.jprol.exceptions.ProlHaltExecutionException;
import com.igormaznitsa.jprol.exceptions.ProlInterruptException;
import com.igormaznitsa.jprol.exceptions.ProlKnowledgeBaseException;
import com.igormaznitsa.jprol.exceptions.ProlPermissionErrorException;
import com.igormaznitsa.jprol.exceptions.RuntimeIOException;
import com.igormaznitsa.jprol.kbase.KnowledgeBase;
import com.igormaznitsa.jprol.kbase.RetractCursor;
import com.igormaznitsa.jprol.kbase.inmemory.ConcurrentInMemoryKnowledgeBase;
import com.igormaznitsa.jprol.libs.AbstractJProlLibrary;
import com.igormaznitsa.jprol.libs.JProlBootstrapLibrary;
import com.igormaznitsa.jprol.logic.io.IoResourceProvider;
import com.igormaznitsa.jprol.logic.triggers.JProlContextTrigger;
import com.igormaznitsa.jprol.logic.triggers.JProlTriggerType;
import com.igormaznitsa.jprol.logic.triggers.TriggerEvent;
import com.igormaznitsa.jprol.trace.JProlContextListener;
import com.igormaznitsa.jprol.trace.TraceEvent;
import com.igormaznitsa.jprol.utils.CloseableIterator;
import com.igormaznitsa.jprol.utils.ProlAssertions;
import com.igormaznitsa.jprol.utils.ProlPair;
import com.igormaznitsa.jprol.utils.ProlUtils;
import com.igormaznitsa.jprol.utils.lazy.LazyExecutorService;
import com.igormaznitsa.jprol.utils.lazy.LazyMap;
import com.igormaznitsa.jprol.utils.lazy.LazySet;
import com.igormaznitsa.jprol.utils.lazy.LazySynchronizedMap;
import com.igormaznitsa.prologparser.ParserContext;
import com.igormaznitsa.prologparser.PrologParser;
import com.igormaznitsa.prologparser.exceptions.PrologParserException;
import com.igormaznitsa.prologparser.terms.OpContainer;
import com.igormaznitsa.prologparser.tokenizer.OpAssoc;
import java.io.File;
import java.io.IOException;
import java.io.InputStream;
import java.io.InputStreamReader;
import java.io.Reader;
import java.io.StringReader;
import java.io.Writer;
import java.lang.reflect.Method;
import java.net.MalformedURLException;
import java.net.URI;
import java.net.URL;
import java.net.URLConnection;
import java.nio.charset.StandardCharsets;
import java.time.Duration;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Collection;
import java.util.Collections;
import java.util.HashMap;
import java.util.HashSet;
import java.util.Iterator;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Optional;
import java.util.Set;
import java.util.concurrent.CompletableFuture;
import java.util.concurrent.CompletionException;
import java.util.concurrent.ConcurrentHashMap;
import java.util.concurrent.CopyOnWriteArrayList;
import java.util.concurrent.ExecutorService;
import java.util.concurrent.ForkJoinPool;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicBoolean;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.concurrent.atomic.AtomicLong;
import java.util.concurrent.atomic.AtomicReference;
import java.util.concurrent.locks.Condition;
import java.util.concurrent.locks.ReentrantLock;
import java.util.function.BiFunction;
import java.util.function.Function;
import java.util.function.Supplier;
import java.util.stream.Collectors;

/**
 * One Prolog session: libraries, flags, the knowledge base, and the tasks started from it.
 */
@SuppressWarnings("this-escape")
public class JProlContext implements AutoCloseable {

  /**
   * Major component of the version reported by {@code version_data}.
   */
  public static final int VERSION_MAJOR = 3;
  /**
   * Minor component of the version reported by {@code version_data}.
   */
  public static final int VERSION_MINOR = 1;
  /**
   * Patch component of the version reported by {@code version_data}.
   */
  public static final int VERSION_PATCH = 1;

  /**
   * Functor of a query read from consulted text.
   */
  protected static final String QUERY = "?-";
  private static final AtomicLong TASK_COUNTER = new AtomicLong();
  private static final JProlBootstrapLibrary BOOTSTRAP_LIBRARY = new JProlBootstrapLibrary();
  private static final JProlSystemFlag[] WRITABLE_SYSTEM_FLAGS = Arrays.stream(
          JProlSystemFlag.values())
      .filter(flag -> !flag.isReadOnly())
      .toArray(JProlSystemFlag[]::new);

  private final String contextId;
  private final Map<String, Map<JProlTriggerType, List<JProlContextTrigger>>> triggers =
      new LazySynchronizedMap<>(ConcurrentHashMap::new);
  private final SharedLazyMap<String, JProlNamedLock> namedLocks;
  private final SharedLazyMap<Term, Object> payloads;
  private final AtomicReference<AsyncCoordinator> asyncCoordinator = new AtomicReference<>();
  private final AtomicReference<Set<String>> dynamicSignatures = new AtomicReference<>();
  private final List<AbstractJProlLibrary> libraries = new CopyOnWriteArrayList<>();
  private final Map<JProlSystemFlag, Term> systemFlags = new ConcurrentHashMap<>(8);
  private final AtomicBoolean disposed = new AtomicBoolean(false);
  private final KnowledgeBase knowledgeBase;
  private final LazyExecutorService asyncTaskExecutorService;
  private final List<JProlContextListener> contextListeners = new CopyOnWriteArrayList<>();
  private final ParserContext parserContext;
  private final KeyValueTermStore globalVariablesStore;
  private final List<IoResourceProvider> ioProviders = new CopyOnWriteArrayList<>();
  private final File currentFolder;
  private final JProlContext parentContext;
  private volatile LibraryLookupSnapshot librarySnapshot = LibraryLookupSnapshot.EMPTY;

  private boolean verify;
  private boolean trace;
  private boolean shareKnowledgeBaseWithAsyncTasks;
  private boolean allowLibrarySignatureConflict;
  private UndefinedPredicateBehavior undefinedPredicateBehaviour;
  private int maxProveStackDepth;

  /**
   * Create instance.
   *
   * @param name          name of the context, must not be null
   * @param currentFolder current file folder for IO  operations
   * @param libs          libraries to be added into context
   */
  public JProlContext(
      final String name,
      final File currentFolder,
      final AbstractJProlLibrary... libs
  ) {
    this(name, currentFolder, ConcurrentInMemoryKnowledgeBase::new, null, libs);
  }

  /**
   * Create instance.
   *
   * @param name                 name of the context, must not be null
   * @param currentFolder        current file folder for IO  operations
   * @param globalVariablesStore global variable store, it is some key value store shared between root and child contexts and allows keep global values, but can't share variables between async tasks. Can be null.
   * @param libs                 libraries to be added into context
   */
  public JProlContext(
      final String name,
      final File currentFolder,
      final KeyValueTermStore globalVariablesStore,
      final AbstractJProlLibrary... libs
  ) {
    this(name, currentFolder, ConcurrentInMemoryKnowledgeBase::new, globalVariablesStore, libs);
  }

  /**
   * Create instance.
   *
   * @param name                  name of the context, must not be null
   * @param currentFolder         current file folder for IO  operations
   * @param knowledgeBaseSupplier function gets context name and supplies instance of knowledge base, must not be null
   * @param libs                  libraries to be added into context
   */
  public JProlContext(
      final String name,
      final File currentFolder,
      final Function<String, KnowledgeBase> knowledgeBaseSupplier,
      final AbstractJProlLibrary... libs
  ) {
    this(name, currentFolder, knowledgeBaseSupplier, null, libs);
  }

  /**
   * Create instance.
   *
   * @param name                  name of the context, must not be null
   * @param currentFolder         current file folder for IO  operations
   * @param knowledgeBaseSupplier function gets context name and supplies instance of knowledge base, must not be null
   * @param globalVariablesStore  global variable store, it is some key value store shared between root and child contexts and allows keep global values, but can't share variables between async tasks. Can be null.
   * @param libs                  libraries to be added into context
   */
  public JProlContext(
      final String name,
      final File currentFolder,
      final Function<String, KnowledgeBase> knowledgeBaseSupplier,
      final KeyValueTermStore globalVariablesStore,
      final AbstractJProlLibrary... libs
  ) {
    this(
        name,
        currentFolder,
        knowledgeBaseSupplier,
        ForkJoinPool::commonPool,
        globalVariablesStore,
        libs
    );
  }

  /**
   * Create instance.
   *
   * @param name                    name of the context, must not be null
   * @param currentFolder           current file folder for IO  operations
   * @param knowledgeBaseSupplier   function gets context name and supplies instance of knowledge base, must not be null
   * @param executorServiceSupplier supplier of executor service for async tasks, must not be null
   * @param globalVariablesStore    global variable store, it is some key value store shared between root and child contexts and allows keep global values, but can't share variables between async tasks. Can be null.
   * @param libs                    libraries to be added into context
   */
  public JProlContext(
      final String name,
      final File currentFolder,
      final Function<String, KnowledgeBase> knowledgeBaseSupplier,
      final Supplier<ExecutorService> executorServiceSupplier,
      final KeyValueTermStore globalVariablesStore,
      final AbstractJProlLibrary... libs
  ) {
    this(
        null,
        name,
        currentFolder,
        knowledgeBaseSupplier.apply(name + "_kbase"),
        executorServiceSupplier,
        emptyMap(),
        emptyList(),
        emptyList(),
        null,
        emptyMap(),
        new SharedLazyMap<>(),
        new SharedLazyMap<>(),
        globalVariablesStore,
        Arrays.asList(libs),
        null
    );
  }

  /**
   * Create instance.
   *
   * @param name name of the context, must not be null
   * @param libs libraries to be added into context
   */
  public JProlContext(final String name, final AbstractJProlLibrary... libs) {
    this(name, ConcurrentInMemoryKnowledgeBase::new, libs);
  }

  /**
   * Create instance.
   *
   * @param name                  name of the context, must not be null
   * @param knowledgeBaseSupplier function gets context name and supplies instance of knowledge base, must not be null
   * @param libs                  libraries to be added into context
   */
  public JProlContext(final String name,
                      final Function<String, KnowledgeBase> knowledgeBaseSupplier,
                      final AbstractJProlLibrary... libs) {
    this(name, new File(System.getProperty("user.home")), knowledgeBaseSupplier, libs);
  }

  private JProlContext(
      final JProlContext parentContext,
      final String contextId,
      final File currentFolder,
      final KnowledgeBase base,
      final Supplier<ExecutorService> executorServiceSupplier,
      final Map<JProlSystemFlag, Term> systemFlags,
      final List<JProlContextListener> contextListeners,
      final List<IoResourceProvider> ioProviders,
      final Set<String> parentDynamicSignatures,
      final Map<String, Map<JProlTriggerType, List<JProlContextTrigger>>> triggers,
      final SharedLazyMap<String, JProlNamedLock> namedLocks,
      final SharedLazyMap<Term, Object> payloads,
      final KeyValueTermStore globalVariablesStore,
      final List<AbstractJProlLibrary> addLibraries,
      final LibraryLookupSnapshot inheritedSnapshot
  ) {
    this.payloads = payloads;
    this.globalVariablesStore = globalVariablesStore;
    this.namedLocks = namedLocks;
    this.parentContext = parentContext;
    this.contextId = requireNonNull(contextId, "Context Id is null");
    this.currentFolder = requireNonNull(currentFolder);
    this.knowledgeBase = requireNonNull(base, "Knowledge base is null");
    this.asyncTaskExecutorService = new LazyExecutorService(executorServiceSupplier);
    this.parserContext = this.createParserContext();

    if (!contextListeners.isEmpty()) {
      this.contextListeners.addAll(contextListeners);
    }

    if (!triggers.isEmpty()) {
      triggers.forEach((k, v) -> {
        final Map<JProlTriggerType, List<JProlContextTrigger>> triggerMap =
            new ConcurrentHashMap<>();
        v.forEach((t, r) -> triggerMap.put(t, new CopyOnWriteArrayList<>(r)));
        this.triggers.put(k, triggerMap);
      });
    }

    for (final JProlSystemFlag flag : WRITABLE_SYSTEM_FLAGS) {
      this.systemFlags.put(flag, flag.getDefaultValue());
    }
    if (!systemFlags.isEmpty()) {
      this.systemFlags.putAll(systemFlags);
    }
    this.onSystemFlagsUpdated();

    if (!ioProviders.isEmpty()) {
      this.ioProviders.addAll(ioProviders);
    }
    if (parentDynamicSignatures != null && !parentDynamicSignatures.isEmpty()) {
      final Set<String> copiedDynamic = ConcurrentHashMap.newKeySet(parentDynamicSignatures.size());
      copiedDynamic.addAll(parentDynamicSignatures);
      this.dynamicSignatures.set(copiedDynamic);
    }

    final boolean fullLibraryProcessingNeeded =
        this.parentContext == null || this.parentContext.knowledgeBase != this.knowledgeBase;

    if (!fullLibraryProcessingNeeded && inheritedSnapshot != null) {
      this.libraries.addAll(addLibraries);
      this.librarySnapshot = inheritedSnapshot;
    } else if (this.parentContext != null) {
      for (int i = addLibraries.size() - 1; i >= 0; i--) {
        this.addLibrary(addLibraries.get(i), fullLibraryProcessingNeeded);
      }
    } else {
      this.addLibrary(BOOTSTRAP_LIBRARY, fullLibraryProcessingNeeded);
      for (final AbstractJProlLibrary lib : addLibraries) {
        if (lib.getClass() != BOOTSTRAP_LIBRARY.getClass()) {
          this.addLibrary(lib, fullLibraryProcessingNeeded);
        }
      }
    }
  }

  private static void clearContextGlobalVariables(final JProlContext context) {
    final String contextGlobalVariablePrefix = ProlUtils.makeContextAwareGlobalValuePrefix(context);
    final KeyValueTermStore store = context.globalVariablesStore;
    if (store != null) {
      store.removeif((s, t) -> s.startsWith(contextGlobalVariablePrefix));
    }
  }

  private static Term procedureIndicator(final Term term) {
    final String signature = term.getSignature();
    final int slash = signature.lastIndexOf('/');
    return newStruct(
        ProlUtils.SIGNATURE_OPERATOR,
        newAtom(signature.substring(0, slash)),
        Terms.newLong(Long.parseLong(signature.substring(slash + 1))));
  }

  private ParserContext createParserContext() {
    final JProlContext owner = this;
    return new ParserContext() {
      @Override
      public boolean hasOpStartsWith(final PrologParser prologParser, final String prefix) {
        return owner.knowledgeBase.hasOperatorStartsWith(owner, prefix);
      }

      @Override
      public OpContainer findOpForName(final PrologParser prologParser, final String opName) {
        final TermOperatorContainer container =
            owner.knowledgeBase.findOperatorForName(owner, opName);
        return container == null ? null : container.asOpContainer();
      }

      @Override
      public int getFlags() {
        return ParserContext.FLAG_ZERO_STRUCT
            | ParserContext.FLAG_ZERO_QUOTATION_CHARCODE
            | ParserContext.FLAG_ZERO_QUOTATION_ALLOWS_WHITESPACE_CHAR
            | ParserContext.FLAG_BLOCK_COMMENTS;
      }
    };
  }

  private AsyncCoordinator ensureAsyncCoordinator() {
    AsyncCoordinator coord = this.asyncCoordinator.get();
    if (coord == null) {
      final AsyncCoordinator created = new AsyncCoordinator();
      if (this.asyncCoordinator.compareAndSet(null, created)) {
        coord = created;
      } else {
        coord = this.asyncCoordinator.get();
      }
    }
    return coord;
  }

  private Set<String> ensureDynamicSignatures() {
    Set<String> set = this.dynamicSignatures.get();
    if (set == null) {
      final Set<String> created = ConcurrentHashMap.newKeySet();
      if (this.dynamicSignatures.compareAndSet(null, created)) {
        set = created;
      } else {
        set = this.dynamicSignatures.get();
      }
    }
    return set;
  }

  /**
   * Get the max prove stack depth of this context.
   *
   * @return the max prove stack depth of this context
   */
  public int getMaxProveStackDepth() {
    return this.maxProveStackDepth;
  }

  /**
   * Find payload associated with a term in the context. The term will be grounded before search.
   *
   * @param term a term for which to find payload, can be null
   * @param <T>  type of expected payload
   * @return optional found value, if term is null then empty
   * @since 3.0.0
   */
  @SuppressWarnings("unchecked")
  public <T> Optional<T> findPayload(final Term term) {
    this.assertNotDisposed();
    if (term == null) {
      return Optional.empty();
    }
    final Map<Term, Object> map = this.payloads.getOrNull();
    return map == null ? Optional.empty() : Optional.ofNullable((T) map.get(term.tryGround()));
  }

  /**
   * Set payload associated with a term or remove if null value. The term will be grounded before save.
   *
   * @param term  target term, must not be null
   * @param value associated value, if it is null then remove value
   * @since 3.0.0
   */
  public void setPayload(final Term term, final Object value) {
    this.assertNotDisposed();
    final Term grounded = term.tryGround();
    if (value == null) {
      final Map<Term, Object> map = this.payloads.getOrNull();
      if (map != null) {
        map.remove(grounded);
      }
    } else {
      this.payloads.getOrCreate().put(grounded, value);
    }
  }

  /**
   * Get unmodifiable map of payloads for the context.
   *
   * @return unmodifable payload map, can't be null
   * @since 3.0.0
   */
  public Map<Term, Object> getPayloadsMap() {
    final Map<Term, Object> map = this.payloads.getOrNull();
    return map == null ? emptyMap() : Collections.unmodifiableMap(map);
  }

  /**
   * Create new string based choice point.
   *
   * @param goal the goal as a string, like "some(A,b)."
   * @return new choice point, must not be null
   * @throws PrologParserException if error during goal parse
   * @since 3.0.0
   */
  public JProlChoicePoint makeChoicePoint(final String goal) {
    return this.makeChoicePoint(goal, null);
  }

  /**
   * Create new string based choice point.
   *
   * @param goal                        the goal as a string, like "some(A,b)."
   * @param choicePointAssociatedObject any object which will be saved in choice point and can be used in predicates, can be null
   * @return new choice point, must not be null
   * @throws PrologParserException if error during goal parse
   * @since 3.0.0
   */
  public JProlChoicePoint makeChoicePoint(final String goal,
                                          final Object choicePointAssociatedObject) {
    return this.makeChoicePoint(goal, choicePointAssociatedObject, null);
  }

  /**
   * Create new string based choice point.
   *
   * @param goal                        the goal as a string, like "some(A,b)."
   * @param choicePointAssociatedObject any object which will be saved in choice point and can be used in predicates, can be null
   * @param predefinedVarValues         map of predefined variable values to be used for goal, can be null
   * @return new choice point, must not be null
   * @throws PrologParserException if error during goal parse
   * @since 3.0.0
   */
  public JProlChoicePoint makeChoicePoint(final String goal,
                                          final Object choicePointAssociatedObject,
                                          final Map<String, Term> predefinedVarValues) {
    final Term parsedGoal = new JProlTreeBuilder(
        this,
        new StringReader(goal),
        true
    ).readPhraseAndMakeTree();
    return this.makeChoicePoint(parsedGoal, choicePointAssociatedObject, predefinedVarValues);
  }

  /**
   * Create new string based choice point.
   *
   * @param goal the goal as a term, must not be null
   * @return new choice point, must not be null
   * @since 3.0.0
   */
  public JProlChoicePoint makeChoicePoint(final Term goal) {
    return this.makeChoicePoint(goal, null);
  }

  /**
   * Create new string based choice point.
   *
   * @param goal                        the goal as a term, must not be null
   * @param choicePointAssociatedObject any object which will be saved in choice point and can be used in predicates, can be null
   * @return new choice point, must not be null
   * @since 3.0.0
   */
  public JProlChoicePoint makeChoicePoint(final Term goal,
                                          final Object choicePointAssociatedObject) {
    return this.makeChoicePoint(goal, choicePointAssociatedObject, null);
  }

  /**
   * Create new string based choice point.
   *
   * @param goal                        the goal as a term, must not be null
   * @param choicePointAssociatedObject any object which will be saved in choice point and can be used in predicates, can be null
   * @param predefinedVarValues         map of predefined variable values to be used for goal, can be null
   * @return new choice point, must not be null
   * @since 3.0.0
   */
  public JProlChoicePoint makeChoicePoint(
      final Term goal,
      final Object choicePointAssociatedObject,
      final Map<String, Term> predefinedVarValues) {
    return new JProlChoicePoint(this, goal, predefinedVarValues, choicePointAssociatedObject);
  }

  /**
   * Method called for uncaught exception to not lost it.
   *
   * @param source exception source context, must not be null
   * @param error  caught error, must not be null
   * @since 3.0.0
   * @see ProlContextUncaughtException
   */
  protected void onUncaughtException(final JProlContext source, final Throwable error) {
    final JProlContext root = this.findRootContext();
    if (this.isRootContext()) {
      throw new ProlContextUncaughtException(source, "JProl uncaught expection", error);
    } else {
      root.onUncaughtException(this, error);
    }
  }

  /**
   * Get flag that executor must be disposed on halt. By default returns false;
   *
   * @param source source context which make call, can't be null
   * @return true if executor should be disposed, false otherwise
   * @since 3.0.0
   */
  protected boolean isDisposeExecutorOnHalt(final JProlContext source) {
    return false;
  }

  /**
   * Get flag to dispose executor on close. False by default.
   *
   * @return true if executor must be disposed, false otherwise
   * @since 3.0.0
   */
  protected boolean isDisposeExecutorOnClose() {
    return false;
  }

  /**
   * Whether this context is share knowledge base with async tasks.
   *
   * @return {@code true} when the condition holds
   */
  public boolean isShareKnowledgeBaseWithAsyncTasks() {
    return this.shareKnowledgeBaseWithAsyncTasks;
  }

  /**
   * Whether this context is root context.
   *
   * @return {@code true} when the condition holds
   */
  public boolean isRootContext() {
    return this.parentContext == null;
  }

  /**
   * Get the parent context of this context.
   *
   * @return the parent context of this context
   */
  public JProlContext getParentContext() {
    return this.parentContext;
  }

  /**
   * Get the current folder of this context.
   *
   * @return the current folder of this context
   */
  public File getCurrentFolder() {
    return this.currentFolder;
  }

  /**
   * Whether this context is verify.
   *
   * @return {@code true} when the condition holds
   */
  public boolean isVerify() {
    return this.verify;
  }

  /**
   * Get the undefined predicate behavior of this context.
   *
   * @return the undefined predicate behavior of this context
   */
  public UndefinedPredicateBehavior getUndefinedPredicateBehavior() {
    return this.undefinedPredicateBehaviour;
  }

  /**
   * Whether this context is trace.
   *
   * @return {@code true} when the condition holds
   */
  public boolean isTrace() {
    return this.trace;
  }

  /**
   * Get the system flag of this context.
   *
   * @param flag the flag
   * @return the system flag of this context
   */
  public Term getSystemFlag(final JProlSystemFlag flag) {
    return this.systemFlags.getOrDefault(flag, flag.getDefaultValue());
  }

  /**
   * Set the system flag of this context.
   *
   * @param flag the flag
   * @param term term to check or store
   */
  public void setSystemFlag(final JProlSystemFlag flag, final Term term) {
    this.assertNotDisposed();
    if (flag.isReadOnly()) {
      throw new IllegalStateException("Flag is marked as read-only: " + flag);
    }
    final Term value = requireNonNull(term.tryGroundOrDefault(null));
    if (!flag.getValueValidator().test(value)) {
      throw new IllegalArgumentException(
          "Illegal value for system flag '" + flag.asText() + "': " + value.getText());
    }
    this.systemFlags.put(flag, value);
    this.onSystemFlagsUpdated();
  }

  private void onSystemFlagsUpdated() {
    this.shareKnowledgeBaseWithAsyncTasks =
        parseBoolean(this.systemFlags.get(JProlSystemFlag.SHARE_KNOWLEDGE_BASE).getText());
    this.verify =
        parseBoolean(this.systemFlags.get(JProlSystemFlag.VERIFY).getText());
    this.trace = parseBoolean(this.systemFlags.get(JProlSystemFlag.TRACE).getText());
    this.allowLibrarySignatureConflict =
        this.systemFlags.get(JProlSystemFlag.ALLOW_LIBRARY_SIGNATURE_CONFLICT) != FALSE;
    this.maxProveStackDepth =
        this.systemFlags.get(JProlSystemFlag.MAX_PROVE_STACK_DEPTH).toNumber().intValue();
    this.undefinedPredicateBehaviour = UndefinedPredicateBehavior
        .find(this.systemFlags.get(JProlSystemFlag.UNKNOWN).getText())
        .orElseThrow(() -> new ProlDomainErrorException(
            Arrays.toString(UndefinedPredicateBehavior.values()),
            this.systemFlags.get(JProlSystemFlag.UNKNOWN))
        );
  }

  /**
   * Registers a listener and returns this context.
   *
   * @param listener listener to register or drop
   * @return the result
   */
  public JProlContext addContextListener(final JProlContextListener listener) {
    this.assertNotDisposed();
    this.contextListeners.add(listener);
    return this;
  }

  /**
   * Unregisters a listener and returns this context.
   *
   * @param listener listener to register or drop
   * @return the result
   */
  public JProlContext removeContextListener(final JProlContextListener listener) {
    this.contextListeners.remove(listener);
    return this;
  }

  /**
   * Registers a provider of named readers and writers and returns this context.
   *
   * @param provider provider of named readers and writers
   * @return the result
   */
  public JProlContext addIoResourceProvider(final IoResourceProvider provider) {
    this.assertNotDisposed();
    this.ioProviders.add(provider);
    return this;
  }

  /**
   * Unregisters an I/O provider and returns this context.
   *
   * @param provider provider of named readers and writers
   * @return the result
   */
  public JProlContext removeIoResourceProvider(final IoResourceProvider provider) {
    this.ioProviders.remove(provider);
    return this;
  }

  /**
   * Reader opened for the named resource, or empty when none is open.
   *
   * @param readerId resource name
   * @return the value when present, otherwise empty
   */
  public Optional<Reader> findResourceReader(final String readerId) {
    this.assertNotDisposed();
    return this.ioProviders.stream()
        .map(x -> x.findReader(this, readerId))
        .filter(Objects::nonNull)
        .findFirst();
  }

  /**
   * Writer opened for the named resource, or empty when none is open.
   *
   * @param writerId resource name
   * @param append   when true, writing continues at the end of the resource
   * @return the value when present, otherwise empty
   */
  public Optional<Writer> findResourceWriter(final String writerId, final boolean append) {
    this.assertNotDisposed();
    return this.ioProviders.stream()
        .map(x -> x.findWriter(this, writerId, append))
        .filter(Objects::nonNull)
        .findFirst();
  }

  /**
   * Get the name of this context.
   *
   * @return the name of this context
   */
  public String getName() {
    return this.contextId;
  }

  void fireTraceEvent(final TraceEvent event, final JProlChoicePoint choicePoint) {
    if (!this.contextListeners.isEmpty()) {
      this.contextListeners.forEach(l -> l.onChoicePointTraceEvent(this, choicePoint, event));
    }
  }

  /**
   * Get the current async task number of this context.
   *
   * @return the current async task number of this context
   */
  public int getCurrentAsyncTaskNumber() {
    final AsyncCoordinator coord = this.asyncCoordinator.get();
    return coord == null ? 0 : coord.tasks.size();
  }

  /**
   * Wait for specified time for all async task completed.
   *
   * @param time time to wait, can be null for unlimited wait
   * @return true if everything ok and all task completed, false if not completed during time
   * @throws InterruptedException if wait id interrupted
   * @since 3.0.0
   */
  public boolean waitAllAsyncTasks(final Duration time) throws InterruptedException {
    this.assertNotDisposed();
    final AsyncCoordinator coord = this.asyncCoordinator.get();
    if (coord == null || coord.tasks.isEmpty()) {
      return !Thread.currentThread().isInterrupted();
    }
    coord.lock.lock();
    try {
      final long maxTime =
          time == null ? Long.MAX_VALUE : System.currentTimeMillis() + time.toMillis();
      while (!coord.tasks.isEmpty() && !Thread.currentThread().isInterrupted()) {
        if (System.currentTimeMillis() >= maxTime) {
          break;
        }
        try {
          if (time == null) {
            coord.condition.await();
          } else {
            final long remaining = Math.max(maxTime - System.currentTimeMillis(), 0L);
            if (!coord.condition.await(remaining, TimeUnit.MILLISECONDS)) {
              break;
            }
          }
        } catch (InterruptedException ex) {
          Thread.currentThread().interrupt();
          throw ex;
        }
      }
      return coord.tasks.isEmpty() && !Thread.currentThread().isInterrupted();
    } finally {
      coord.lock.unlock();
    }
  }

  private void signalAllConditions() {
    final AsyncCoordinator coord = this.asyncCoordinator.get();
    if (coord != null) {
      coord.signalAll();
    }
  }

  private void onAsyncTaskCompleted(
      final long id,
      final JProlContext copyContext,
      final JProlContextListener contextListener,
      final Throwable error
  ) {
    final List<JProlContextListener> listeners = List.copyOf(this.contextListeners);
    try {
      this.removeContextListener(contextListener);
      if (error != null && !listeners.isEmpty()) {
        if (!(error instanceof ProlChoicePointInterruptedException)) {
          listeners.forEach(x -> {
            try {
              if (error instanceof ProlAbortExecutionException) {
                x.onAsyncTaskAborted(this, copyContext, id, (ProlAbortExecutionException) error);
              } else {
                x.onAsyncUncaughtTaskException(this, copyContext, id, error);
              }
            } catch (Exception ex) {
              this.onUncaughtException(this, ex);
            }
          });
        }
      }
    } finally {
      final AsyncCoordinator coord = this.asyncCoordinator.get();
      if (coord != null) {
        coord.tasks.remove(id);
        coord.signalAll();
      }
      copyContext.dispose();
    }
  }

  private void assertConcurrentKnowledgeBase() {
    if (!this.knowledgeBase.isConcurrent()) {
      throw new ProlKnowledgeBaseException("Async operations requires concurrent knowledge base");
    }
  }

  /**
   * Prove the goal asynchronously, all variants.
   *
   * @param goal                        the target goal
   * @param choicePointAssociatedObject any object to be associated with created choice points, can be null
   * @param shareKnowledgeBase          if true then make copy of
   * @return a future contains counter of successful goal prove
   */
  public CompletableFuture<Term> asyncProveAll(final Term goal,
                                               final Object choicePointAssociatedObject,
                                               final boolean shareKnowledgeBase) {
    return this.startAsyncProve(goal, choicePointAssociatedObject, shareKnowledgeBase, true);
  }

  /**
   * Prove the goal asynchronously, only once.
   *
   * @param goal                        the target goal
   * @param choicePointAssociatedObject any object to be associated with created choice points, can be null
   * @param shareKnowledgeBase          if true then make copy of
   * @return a future contains result term of prove
   */
  public CompletableFuture<Term> asyncProveOnce(final Term goal,
                                                final Object choicePointAssociatedObject,
                                                final boolean shareKnowledgeBase) {
    return this.startAsyncProve(goal, choicePointAssociatedObject, shareKnowledgeBase, false);
  }

  private CompletableFuture<Term> startAsyncProve(
      final Term goal,
      final Object choicePointAssociatedObject,
      final boolean shareKnowledgeBase,
      final boolean proveAllVariants
  ) {
    this.assertNotDisposed();
    this.assertConcurrentKnowledgeBase();
    requireNonNull(goal);

    final long taskId = TASK_COUNTER.incrementAndGet();
    final JProlContext contextCopy = this.copyInstance(shareKnowledgeBase, false);
    final AsyncTaskFuture future = new AsyncTaskFuture(contextCopy);
    final JProlContextListener rootContextListener = new JProlContextListener() {
      @Override
      public void onContextDispose(final JProlContext source) {
        source.removeContextListener(this);
        future.cancel(true);
      }
    };

    this.addContextListener(rootContextListener);
    this.ensureAsyncCoordinator().tasks.put(taskId, future);
    this.notifyAsyncTaskStarted(contextCopy, taskId, future);

    try {
      this.asyncTaskExecutorService.execute(() ->
          this.runAsyncProveTask(
              taskId,
              goal,
              choicePointAssociatedObject,
              proveAllVariants,
              contextCopy,
              rootContextListener,
              future
          ));
    } catch (Throwable submitError) {
      this.onAsyncTaskCompleted(taskId, contextCopy, rootContextListener, submitError);
      future.completeExceptionally(submitError);
    }

    return future;
  }

  private void notifyAsyncTaskStarted(
      final JProlContext contextCopy,
      final long taskId,
      final CompletableFuture<Term> future
  ) {
    if (this.contextListeners.isEmpty()) {
      return;
    }
    for (final JProlContextListener listener : this.contextListeners) {
      try {
        listener.onAsyncTaskStarted(this, contextCopy, taskId, future);
      } catch (Throwable ex) {
        this.onUncaughtException(this, ex);
      }
    }
  }

  private void runAsyncProveTask(
      final long taskId,
      final Term goal,
      final Object choicePointAssociatedObject,
      final boolean proveAllVariants,
      final JProlContext contextCopy,
      final JProlContextListener rootContextListener,
      final AsyncTaskFuture future
  ) {
    Throwable error = null;
    try {
      if (!future.attachRunner(Thread.currentThread())) {
        return;
      }
      final JProlChoicePoint asyncGoal =
          contextCopy.makeChoicePoint(goal, choicePointAssociatedObject);
      final Term result;
      if (proveAllVariants) {
        int proved = 0;
        while (!this.isDisposed() && !contextCopy.isDisposed()) {
          if (asyncGoal.prove() == null) {
            break;
          }
          proved++;
        }
        if (!contextCopy.isDisposed()) {
          contextCopy.dispose();
        }
        result = Terms.newLong(proved);
      } else {
        result = asyncGoal.prove();
        asyncGoal.resetLogicalAlternativesFlag();
      }
      future.detachRunner();
      future.complete(result);
    } catch (Throwable ex) {
      future.detachRunner();
      if (ex instanceof ProlHaltExecutionException) {
        this.notifyHalt();
      }
      error = ex;
      final Throwable failure = (ex instanceof CompletionException
          && ex.getCause() instanceof ProlInterruptException)
          ? ex
          : new ProlForkExecutionException("Error during async/1", goal, new Throwable[] {ex});
      future.completeExceptionally(failure);
    } finally {
      future.detachRunner();
      this.onAsyncTaskCompleted(taskId, contextCopy, rootContextListener, error);
    }
  }

  /**
   * Get the async task executor service of this context.
   *
   * @return the async task executor service of this context
   */
  public ExecutorService getAsyncTaskExecutorService() {
    this.assertNotDisposed();
    return this.asyncTaskExecutorService;
  }

  private Optional<JProlNamedLock> findLockerForId(final String lockerId,
                                                   final boolean createIfAbsent) {
    if (createIfAbsent) {
      return Optional.of(
          this.namedLocks.getOrCreate().computeIfAbsent(lockerId, s -> new JProlNamedLock()));
    }
    final Map<String, JProlNamedLock> map = this.namedLocks.getOrNull();
    return map == null ? Optional.empty() : Optional.ofNullable(map.get(lockerId));
  }

  /**
   * Acquires the named reentrant lock, waiting while another thread owns it.
   *
   * @param lockId name of the reentrant lock
   * @throws InterruptedException when the calling thread is interrupted while waiting
   */
  public void lockFor(final String lockId) throws InterruptedException {
    this.assertNotDisposed();
    try {
      this.findLockerForId(lockId, true)
          .orElseThrow(
              () -> new IllegalArgumentException("Named locker is not presented: " + lockId))
          .acquire();
    } catch (InterruptedException ex) {
      Thread.currentThread().interrupt();
      throw new InterruptedException("Locker wait has been interrupted: " + lockId);
    }
  }

  /**
   * Acquires the named lock when this thread can do so without waiting.
   *
   * @param lockId name of the reentrant lock
   * @return {@code true} when the call succeeds
   */
  public boolean tryLockFor(final String lockId) {
    this.assertNotDisposed();
    return this.findLockerForId(lockId, true)
        .orElseThrow(
            () -> new IllegalArgumentException("Named locker is not presented: " + lockId))
        .tryAcquire();
  }

  /**
   * Releases one acquisition of the named lock held by this thread.
   *
   * @param lockId name of the reentrant lock
   */
  public void unlockFor(final String lockId) {
    this.findLockerForId(lockId, false)
        .orElseThrow(
            () -> new IllegalArgumentException("Named locker is not presented: " + lockId))
        .release();
  }

  private void assertNotDisposed() {
    if (this.isDisposed()) {
      throw new ProlException("Context is disposed: " + this.contextId);
    }
  }

  /**
   * Add and register a library in context, the library will be fully processed and all internal library consult completed.
   *
   * @param library library to be added, must not be null
   * @return true if added, false otherwise
   * @throws NullPointerException if library object is null
   */
  public boolean addLibrary(final AbstractJProlLibrary library) {
    return this.addLibrary(library, true);
  }

  /**
   * Add library into context. If library class already presented then library will be ignored.
   *
   * @param library        library to be added, must not be null
   * @param fullProcessing if true then make fully search of consult annotations in library and process them, if false then library just added into internal store
   * @return true if successfully added, false if library class already presented in internal store
   * @throws NullPointerException if library object is null
   * @since 3.0.0
   */
  public boolean addLibrary(final AbstractJProlLibrary library, final boolean fullProcessing) {
    this.assertNotDisposed();
    requireNonNull(library, "Library is null");

    for (final AbstractJProlLibrary existing : this.libraries) {
      if (existing.getClass() == library.getClass()) {
        return false;
      }
    }

    this.libraries.add(0, library);
    this.librarySnapshot = LibraryLookupSnapshot.build(this.libraries);

    if (fullProcessing) {
      this.consultLibraryAnnotations(library);
    }

    this.contextListeners.forEach(y -> {
      try {
        y.onLibraryAdded(this, library);
      } catch (Exception ex) {
        this.onUncaughtException(this, ex);
      }
    });

    return true;
  }

  private void consultLibraryAnnotations(final AbstractJProlLibrary library) {
    final StringBuilder consultBuffer = new StringBuilder();

    final JProlConsultText consultText = library.getClass().getAnnotation(JProlConsultText.class);
    if (consultText != null) {
      final String text = String.join("\n", consultText.value());
      if (!text.isEmpty()) {
        consultBuffer.append(text);
      }
    }

    final JProlConsultFile consultFile = library.getClass().getAnnotation(JProlConsultFile.class);
    if (consultFile != null) {
      final String resourceText = Arrays.stream(consultFile.value())
          .filter(x -> !(x == null || x.trim().isEmpty()))
          .map(File::new)
          .map(x -> {
            try {
              return ProlUtils.readAsUtf8(x);
            } catch (IOException ex) {
              throw new RuntimeIOException("Can't read file: " + x, ex);
            }
          })
          .collect(Collectors.joining("\n"));
      consultBuffer.append(resourceText);
    }

    final JProlConsultUrl consultUrls = library.getClass().getAnnotation(JProlConsultUrl.class);
    if (consultUrls != null) {
      final String resourceText = Arrays.stream(consultUrls.value())
          .filter(x -> !(x == null || x.trim().isEmpty()))
          .map(x -> {
            try {
              return URI.create(x).toURL();
            } catch (MalformedURLException ex) {
              throw new IllegalArgumentException("Malformed URL: " + x, ex);
            }
          })
          .map(this::readUrlUtf8)
          .collect(Collectors.joining("\n"));
      consultBuffer.append(resourceText);
    }

    final JProlConsultResource consultResource =
        library.getClass().getAnnotation(JProlConsultResource.class);
    if (consultResource != null) {
      final String resourceText = Arrays.stream(consultResource.value())
          .filter(x -> !(x == null || x.trim().isEmpty()))
          .map(path -> this.readClasspathResourceUtf8(library.getClass(), path))
          .collect(Collectors.joining("\n"));
      consultBuffer.append(resourceText);
    }

    if (consultBuffer.length() > 0) {
      this.consult(new StringReader(consultBuffer.toString()), null, false);
    }
  }

  private String readClasspathResourceUtf8(final Class<?> ownerClass, final String resourcePath) {
    try (final InputStream stream = ownerClass.getResourceAsStream(resourcePath)) {
      if (stream == null) {
        throw new NullPointerException("Can't find resource: " + resourcePath);
      }
      return this.readStreamUtf8(stream);
    } catch (IOException ex) {
      throw new RuntimeIOException("Can't read resource for IO error", ex);
    }
  }

  private String readUrlUtf8(final URL url) {
    try {
      final URLConnection connection = url.openConnection();
      try (final InputStream stream = connection.getInputStream()) {
        return this.readStreamUtf8(stream);
      }
    } catch (IOException ex) {
      throw new RuntimeIOException("Can't read resource for IO error", ex);
    }
  }

  private String readStreamUtf8(final InputStream stream) {
    final StringBuilder buffer = new StringBuilder();
    try (final Reader reader = new InputStreamReader(stream, StandardCharsets.UTF_8)) {
      final char[] chunk = new char[2048];
      while (!this.isDisposed()) {
        final int count = reader.read(chunk);
        if (count < 0) {
          break;
        }
        buffer.append(chunk, 0, count);
      }
    } catch (IOException ex) {
      throw new RuntimeIOException("Can't read resource for IO error", ex);
    }
    return buffer.toString();
  }

  /**
   * Get the knowledge base of this context.
   *
   * @return the knowledge base of this context
   */
  public KnowledgeBase getKnowledgeBase() {
    return this.knowledgeBase;
  }

  /**
   * Unregisters a library and reports whether it was present.
   *
   * @param library library to register or drop
   * @return {@code true} when the call succeeds
   */
  public boolean removeLibrary(final AbstractJProlLibrary library) {
    this.assertNotDisposed();

    if (library == null) {
      throw new IllegalArgumentException("Library must not be null");
    }
    final boolean result = this.libraries.remove(library);
    if (result) {
      this.librarySnapshot = LibraryLookupSnapshot.build(this.libraries);
      this.contextListeners.forEach(x -> x.onLibraryRemoved(this, library));
    }
    return result;
  }

  /**
   * Processor that will run the goal, or the null invoker when the goal is unknown.
   *
   * @param predicate goal whose arguments are the predicate arguments
   * @return the result
   */
  public PredicateInvoker findProcessor(final TermStruct predicate) {
    final LibraryLookupSnapshot snap = this.librarySnapshot;
    if (!snap.hasCustomProcessorHook) {
      return snap.processors.getOrDefault(predicate.getSignature(), NULL_INVOKER);
    }
    for (final AbstractJProlLibrary lib : this.libraries) {
      final PredicateInvoker found = lib.findPredicateProcessor(predicate);
      if (found != null) {
        return found;
      }
    }
    return NULL_INVOKER;
  }

  /**
   * Whether this context is zero arity predicate for name.
   *
   * @param name name to resolve
   * @return {@code true} when the condition holds
   */
  public boolean hasZeroArityPredicateForName(final String name) {
    final LibraryLookupSnapshot snap = this.librarySnapshot;
    if (!snap.hasCustomZeroArityHook) {
      return snap.zeroArityNames.contains(name);
    }
    for (final AbstractJProlLibrary lib : this.libraries) {
      if (lib.hasZeroArityPredicate(name)) {
        return true;
      }
    }
    return false;
  }

  /**
   * Library clauses registered for the predicate indicator.
   *
   * @param predicateIndicator predicate indicator term
   * @return the result
   */
  public List<TermStruct> findAllForPredicateIndicatorInLibs(final Term predicateIndicator) {
    return this.libraries.stream()
        .flatMap(lib -> lib.findAllForPredicateIndicator(predicateIndicator).stream())
        .collect(toList());
  }

  /**
   * Library processors registered for the signature, in library order.
   *
   * @param signature predicate indicator in {@code name/arity} form
   * @return the result
   */
  public List<PredicateInvoker> findAllPredicateInvokersForSignature(final String signature) {
    return this.libraries.stream()
        .flatMap(lib -> lib.findAllPredicateInvokersForSignature(signature).stream())
        .collect(toList());
  }

  /**
   * Whether this context is predicate at library for signature.
   *
   * @param signature predicate indicator in {@code name/arity} form
   * @return {@code true} when the condition holds
   */
  public boolean hasPredicateAtLibraryForSignature(final String signature) {
    return this.librarySnapshot.staticSignatures.contains(signature);
  }

  /**
   * Whether this context is system operator.
   *
   * @param name name to resolve
   * @return {@code true} when the condition holds
   */
  public boolean isSystemOperator(final String name) {
    return this.librarySnapshot.systemOperators.containsKey(name);
  }

  /**
   * Operator registered under that name in a library or the knowledge base.
   *
   * @param name name to resolve
   * @return the result
   */
  public TermOperatorContainer findSystemOperatorForName(final String name) {
    return this.librarySnapshot.systemOperators.get(name);
  }

  /**
   * Operator with this name and associativity, or null when none is registered.
   *
   * @param name name to resolve
   * @param associativity the associativity
   * @return the result
   */
  public TermOperator findSystemOperatorForNameAndAssociativity(final String name,
                                                                final OpAssoc associativity) {
    final TermOperatorContainer container = this.librarySnapshot.systemOperators.get(name);
    return container == null ? null : container.getForExactType(associativity);
  }

  /**
   * Libraries of this context, in priority order.
   *
   * @return the result
   */
  public Iterator<AbstractJProlLibrary> makeLibraryIterator() {
    this.assertNotDisposed();
    return this.libraries.iterator();
  }

  /**
   * Whether this context is system operator starts with.
   *
   * @param str the str
   * @return {@code true} when the condition holds
   */
  public boolean hasSystemOperatorStartsWith(final String str) {
    return this.librarySnapshot.systemOperatorPrefixes.contains(str);
  }

  private boolean waitStartedTasksCompletion(final Duration timeout) {
    final AsyncCoordinator coord = this.asyncCoordinator.get();
    if (coord == null || coord.tasks.isEmpty()) {
      return true;
    }
    coord.lock.lock();
    try {
      final long endTime = System.currentTimeMillis() + timeout.toMillis();
      while (!coord.tasks.isEmpty()) {
        final long delay = endTime - System.currentTimeMillis();
        if (delay <= 0L) {
          break;
        }
        if (!coord.condition.await(delay, TimeUnit.MILLISECONDS)) {
          break;
        }
      }
      return coord.tasks.isEmpty();
    } catch (InterruptedException ex) {
      Thread.currentThread().interrupt();
      return coord.tasks.isEmpty();
    } finally {
      coord.lock.unlock();
    }
  }

  /**
   * Cancels tasks started from this context.
   */
  public void cancelAllAsyncTasks() {
    this.assertNotDisposed();
    final AsyncCoordinator coord = this.asyncCoordinator.get();
    if (coord != null) {
      coord.tasks.values().forEach(x -> x.cancel(true));
    }
  }

  /**
   * Releases this context. When {@code disposeExecutor} is true, also shuts down the task
   * executor.
   */
  public void dispose() {
    this.dispose(false);
  }

  /**
   * Releases this context. When {@code disposeExecutor} is true, also shuts down the task
   * executor.
   *
   * @param disposeExecutor when true, also shuts down the task executor
   */
  public void dispose(final boolean disposeExecutor) {
    if (this.disposed.compareAndSet(false, true)) {
      try {
        this.contextListeners.forEach(listener -> {
          try {
            listener.onContextDispose(this);
          } catch (Exception ex) {
            this.onUncaughtException(this, ex);
          }
        });

        final AsyncCoordinator coord = this.asyncCoordinator.get();
        if (coord != null) {
          coord.tasks.values().forEach(x -> x.cancel(true));
        }

        if (this.isRootContext()) {
          final Map<String, JProlNamedLock> lockMap = this.namedLocks.getOrNull();
          if (lockMap != null) {
            lockMap.forEach((key, value) -> {
              try {
                value.abandon();
              } catch (Exception ex) {
                this.onUncaughtException(this, ex);
              }
            });
            lockMap.clear();
          }
        }

        if (this.isRootContext() && disposeExecutor) {
          this.asyncTaskExecutorService.shutdown();
        }
        if (coord != null) {
          coord.signalAll();
          this.waitStartedTasksCompletion(Duration.ofSeconds(15));
          coord.tasks.clear();
        }

        if (!this.triggers.isEmpty()) {
          this.triggers.values().stream()
              .flatMap(x -> x.values().stream())
              .flatMap(Collection::stream)
              .distinct()
              .forEach(x -> {
                try {
                  x.onContextDispose(this);
                } catch (Exception ex) {
                  this.onUncaughtException(this, ex);
                }
              });
          this.triggers.clear();
        }

        this.libraries.forEach(library -> {
          try {
            library.onContextDispose(this);
          } catch (Throwable ex) {
            this.onUncaughtException(this, ex);
          } finally {
            if (this.isRootContext()) {
              try {
                library.release();
              } catch (Throwable ex) {
                this.onUncaughtException(this, ex);
              }
            }
          }
        });
        final List<AbstractJProlLibrary> copyOfLibraries = List.copyOf(this.libraries);
        this.libraries.clear();
        this.librarySnapshot = LibraryLookupSnapshot.EMPTY;
        if (!copyOfLibraries.isEmpty() && !this.contextListeners.isEmpty()) {
          this.contextListeners.forEach(x -> copyOfLibraries.forEach(y -> {
            try {
              x.onLibraryRemoved(this, y);
            } catch (Exception ex) {
              this.onUncaughtException(this, ex);
            }
          }));
        }
        this.contextListeners.clear();

        if (this.isRootContext()) {
          final Map<Term, Object> payloadMap = this.payloads.getOrNull();
          if (payloadMap != null) {
            payloadMap.clear();
          }

          if (disposeExecutor) {
            this.asyncTaskExecutorService.shutdownNow();
            this.signalAllConditions();
            try {
              Method methodClose = null;
              try {
                methodClose = this.asyncTaskExecutorService.getClass().getMethod("close");
              } catch (NoSuchMethodException ex) {
                methodClose = null;
              }
              if (methodClose != null) {
                methodClose.invoke(this.asyncTaskExecutorService);
              }
            } catch (Throwable ex) {
              this.onUncaughtException(this, ex);
            }
          }
        }
      } finally {
        clearContextGlobalVariables(this);
      }
    }
  }

  /**
   * Whether this context is disposed.
   *
   * @return {@code true} when the condition holds
   */
  public boolean isDisposed() {
    return this.disposed.get();
  }

  /**
   * Registers a trigger for a predicate indicator.
   *
   * @param trigger the trigger
   */
  public void addTrigger(final JProlContextTrigger trigger) {
    this.assertNotDisposed();
    trigger.getSignatures().forEach((signature, types) -> {
      String validatedSignature = ProlUtils.reassembleSignatureOrNull(signature);
      if (validatedSignature == null) {
        throw new IllegalArgumentException("Illegal signature format: " + signature);
      }
      validatedSignature = ProlUtils.normalizeSignature(validatedSignature);
      final Map<JProlTriggerType, List<JProlContextTrigger>> map =
          this.triggers.computeIfAbsent(validatedSignature, key -> new ConcurrentHashMap<>());
      types.forEach(x -> map.computeIfAbsent(x, key -> new CopyOnWriteArrayList<>()).add(trigger));
    });
  }

  /**
   * Unregisters the trigger for the signature and reports whether one was present.
   *
   * @param trigger the trigger
   */
  public void removeTrigger(final JProlContextTrigger trigger) {
    this.assertNotDisposed();
    if (this.triggers.isEmpty()) {
      return;
    }
    this.triggers.values()
        .forEach(map -> map.values().forEach(x -> x.removeIf(next -> next == trigger)));
  }

  /**
   * Unregisters the trigger for the signature and reports whether one was present.
   *
   * @param signature predicate indicator in {@code name/arity} form
   * @return {@code true} when the call succeeds
   */
  public boolean removeTrigger(final String signature) {
    this.assertNotDisposed();
    return this.triggers.remove(signature) != null;
  }

  /**
   * Whether this context is trigger.
   *
   * @param signature predicate indicator in {@code name/arity} form
   * @param triggerType the trigger type
   * @return {@code true} when the condition holds
   */
  public boolean hasTrigger(final String signature,
                            final JProlTriggerType triggerType) {
    this.assertNotDisposed();
    final Map<JProlTriggerType, List<JProlContextTrigger>> map = this.triggers.get(signature);
    return map != null && map.containsKey(triggerType);
  }

  /**
   * Reports a call to a predicate that no library and no dynamic clause defines.
   *
   * @param choicePoint choice point proving this goal
   * @param signature predicate indicator in {@code name/arity} form
   * @param term term to check or store
   */
  public void notifyAboutUndefinedPredicate(final JProlChoicePoint choicePoint,
                                            final String signature, final Term term) {
    this.assertNotDisposed();
    switch (this.getUndefinedPredicateBehavior()) {
      case ERROR: {
        if (!this.isDynamicSignature(signature)) {
          throw new ProlExistenceErrorException("procedure",
              "Undefined predicate: " + signature, procedureIndicator(term));
        }
      }
      break;
      case WARNING: {
        this.contextListeners
            .forEach(x -> x.onUndefinedPredicateWarning(this, choicePoint, signature));
      }
      break;
      case FAIL: {
      }
      break;
      default:
        throw new Error("Unexpected behavior: " + this.getUndefinedPredicateBehavior());
    }
  }

  /**
   * Notifies triggers registered for the signature.
   *
   * @param signature predicate indicator in {@code name/arity} form
   * @param struct the struct
   * @param triggerType the trigger type
   */
  public void notifyTriggersForSignature(final String signature,
                                         final Term struct,
                                         final JProlTriggerType triggerType) {
    this.assertNotDisposed();

    final Map<JProlTriggerType, List<JProlContextTrigger>> triggerMap =
        this.triggers.get(signature);
    if (triggerMap != null && triggerMap.containsKey(triggerType)) {
      final List<JProlContextTrigger> registered = triggerMap.get(triggerType);
      if (registered != null && !registered.isEmpty()) {
        final TriggerEvent triggerEvent = new TriggerEvent(this, struct, signature, triggerType);
        registered.forEach(x -> x.onTriggerEvent(triggerEvent));
      }
    }
  }

  /**
   * Consult script provided as String
   *
   * @param script script, must not be null
   * @since 3.0.0
   */
  public void consult(final String script) {
    this.consult(new StringReader(script));
  }

  /**
   * Consult script provided as a Reader
   *
   * @param reader script reader, must not be null
   */
  public void consult(final Reader reader) {
    this.consult(reader, null);
  }

  /**
   * Predicate indicators recorded as dynamic.
   *
   * @return the result
   */
  public Set<String> findDynamicSignatures() {
    this.assertNotDisposed();
    final Set<String> set = this.dynamicSignatures.get();
    return set == null ? new LazySet<>() : new LazySet<>(set);
  }

  /**
   * Records predicate indicators that {@code asserta/1} and {@code assertz/1} may modify.
   *
   * @param signatures predicate indicators to record as dynamic
   * @param sourcePosition source position stored on the created term
   */
  public void addDynamicSignatures(final Set<String> signatures,
                                   final SourcePosition sourcePosition) {
    this.assertNotDisposed();

    for (final String signature : signatures) {
      if (signature == null) {
        throw new NullPointerException();
      }
      this.assertSignatureNotStaticallyPresented(signature, sourcePosition);
    }

    if (!signatures.isEmpty()) {
      this.ensureDynamicSignatures().addAll(signatures);
    }
  }

  /**
   * Rejects a signature that a loaded library already defines, unless library conflicts are
   * allowed.
   *
   * @param signature predicate indicator in {@code name/arity} form
   * @param sourcePosition source position stored on the created term
   */
  protected void assertSignatureNotStaticallyPresented(final String signature,
                                                       final SourcePosition sourcePosition) {
    if (!this.allowLibrarySignatureConflict && this.hasPredicateAtLibraryForSignature(signature)) {
      final String libraryName =
          this.libraries.stream()
              .filter(x -> x.hasPredicateForSignature(signature))
              .findFirst()
              .map(x -> x.getLibraryUid() + " (" + x.getClass().getCanonicalName() + ')')
              .orElse("<UNKNOWN>");
      throw new ProlPermissionErrorException("modify", "static_procedure",
          "Signature '" + signature + "'is statically defined in " + libraryName + " library",
          newAtom(signature, Objects.requireNonNullElse(sourcePosition, UNKNOWN)));
    }
  }

  /**
   * Forgets the predicate indicators recorded as dynamic.
   */
  public void clearDynamicSignatures() {
    this.assertNotDisposed();
    final Set<String> set = this.dynamicSignatures.get();
    if (set != null) {
      set.clear();
    }
  }

  /**
   * Whether this context is dynamic signature.
   *
   * @param termSignature the term signature
   * @return {@code true} when the condition holds
   */
  public boolean isDynamicSignature(final String termSignature) {
    final Set<String> set = this.dynamicSignatures.get();
    return set != null && set.contains(termSignature);
  }

  private boolean doClauseInKnowledgeBase(
      final Term term,
      final boolean expectedIndicator,
      final BiFunction<String, TermStruct, Boolean> processingFunction,
      final boolean falseOnViolation
  ) {
    this.assertNotDisposed();
    final String signature;
    final TermStruct termStruct;

    if (expectedIndicator) {
      signature = ProlUtils.indicatorAsStringOrNull(term);
      if (signature == null) {
        throw new ProlDomainErrorException("indicator", term);
      }
      termStruct = (TermStruct) term;
    } else {
      if (term.getTermType() == STRUCT) {
        termStruct = (TermStruct) term;
      } else {
        ProlAssertions.assertCallable(term);
        termStruct = newStruct(term);
      }
      signature = termStruct.isClause()
          ? termStruct.getArgumentAt(0).getSignature()
          : termStruct.getSignature();
    }

    this.assertSignatureNotStaticallyPresented(signature, term.getSourcePosition());

    if (this.isDynamicSignature(signature)) {
      return processingFunction.apply(signature, termStruct);
    }
    if (falseOnViolation) {
      return false;
    }
    throw new ProlPermissionErrorException("modify", "static_procedure",
        "Allowed only for dynamic predicates " + signature,
        newAtom(signature, term.getSourcePosition()));
  }

  /**
   * Asserts the clause so it is tried before the clauses already stored.
   *
   * @param term term to check or store
   * @return {@code true} when the call succeeds
   */
  public boolean assertA(final Term term) {
    return this.doClauseInKnowledgeBase(term,
        false,
        (signature, struct) -> this.knowledgeBase.assertA(
            this,
            struct.canContainVariables() ? (TermStruct) struct.makeClone() : struct
        ),
        false);
  }

  /**
   * Asserts the clause so it is tried after the clauses already stored.
   *
   * @param term term to check or store
   * @return {@code true} when the call succeeds
   */
  public boolean assertZ(final Term term) {
    return this.doClauseInKnowledgeBase(term,
        false,
        (signature, struct) -> this.knowledgeBase.assertZ(
            this,
            struct.canContainVariables() ? (TermStruct) struct.makeClone() : struct
        ),
        false);
  }

  /**
   * Retracts every dynamic clause that matches the term.
   *
   * @param term term to check or store
   * @return {@code true} when the call succeeds
   */
  public boolean retractAll(final Term term) {
    return this.doClauseInKnowledgeBase(term,
        false,
        (signature, struct) -> this.knowledgeBase.retractAll(this, struct), true);
  }

  /**
   * Removes every clause of the dynamic predicate named by the indicator.
   *
   * @param term term to check or store
   * @return {@code true} when the call succeeds
   */
  public boolean abolish(final Term term) {
    final Term indicator = term.tryGround();
    ProlAssertions.assertIndicator(indicator);
    return this.doClauseInKnowledgeBase(term,
        true,
        (signature, struct) -> this.knowledgeBase.abolish(this, signature), false);
  }

  /**
   * Retracts the first dynamic clause that matches the term.
   *
   * @param term term to check or store
   * @return {@code true} when the call succeeds
   */
  public boolean retractA(final Term term) {
    return this.doClauseInKnowledgeBase(term,
        false,
        (signature, struct) -> this.knowledgeBase.retractA(this, struct), false);
  }

  /**
   * Cursor that retracts matching dynamic clauses one by one.
   *
   * @param term term to check or store
   * @return the result
   */
  public RetractCursor openRetract(final Term term) {
    final TermStruct clause = this.requireDynamicClause(term);
    return this.knowledgeBase.openRetract(this, clause);
  }

  private TermStruct requireDynamicClause(final Term term) {
    this.assertNotDisposed();
    final TermStruct termStruct;
    if (term.getTermType() == STRUCT) {
      termStruct = (TermStruct) term;
    } else {
      ProlAssertions.assertCallable(term);
      termStruct = newStruct(term);
    }
    final String signature = termStruct.isClause()
        ? termStruct.getArgumentAt(0).getSignature()
        : termStruct.getSignature();
    this.assertSignatureNotStaticallyPresented(signature, term.getSourcePosition());
    if (this.isDynamicSignature(signature)) {
      return termStruct;
    }
    throw new ProlPermissionErrorException("modify", "static_procedure",
        "Allowed only for dynamic predicates " + signature,
        newAtom(signature, term.getSourcePosition()));
  }

  /**
   * Retracts the last dynamic clause that matches the term.
   *
   * @param term term to check or store
   * @return {@code true} when the call succeeds
   */
  public boolean retractZ(final Term term) {
    return this.doClauseInKnowledgeBase(term,
        false,
        (signature, struct) -> this.knowledgeBase.retractZ(this, struct), false);
  }

  /**
   * Reads Prolog clauses and directives into this context.
   *
   * @param script Prolog source text
   * @param queryInteractor handler for {@code ?-} directives, or {@code null} to ignore them
   */
  public void consult(final String script, final QueryInteractor queryInteractor) {
    this.consult(new StringReader(script), queryInteractor);
  }

  /**
   * Reads Prolog clauses and directives into this context.
   *
   * @param source Prolog source
   * @param queryInteractor handler for {@code ?-} directives, or {@code null} to ignore them
   */
  public void consult(final Reader source, final QueryInteractor queryInteractor) {
    this.consult(source, queryInteractor, true);
  }

  /**
   * Reads Prolog clauses and directives into this context.
   *
   * @param source Prolog source
   * @param queryInteractor handler for {@code ?-} directives, or {@code null} to ignore them
   * @param checkLibraryConflicts when true, a clause that clashes with a library predicate is
   *     rejected
   */
  protected void consult(
      final Reader source,
      final QueryInteractor queryInteractor,
      final boolean checkLibraryConflicts
  ) {
    try (final JProlTreeBuilder treeBuilder = new JProlTreeBuilder(this, source, false)) {
      do {
        final Term nextItem = treeBuilder.readPhraseAndMakeTree();
        if (nextItem == null) {
          break;
        }

        final SourcePosition sourcePosition = nextItem.getSourcePosition();

        try {
          switch (nextItem.getTermType()) {
            case ATOM: {
              if (checkLibraryConflicts) {
                this.assertSignatureNotStaticallyPresented(nextItem.getSignature(), sourcePosition);
              }
              this.knowledgeBase.assertZ(this, newStruct(nextItem));
            }
            break;
            case STRUCT: {
              final TermStruct struct = (TermStruct) nextItem;
              final Term functor = struct.getFunctor();

              if (functor.getTermType() == TermType.OPERATOR) {
                final TermOperator op = (TermOperator) functor;
                final String text = op.getText();
                final OpAssoc type = op.getType();

                if (struct.isClause()) {
                  switch (type) {
                    case XFX: {
                      final Term head = struct.getArgumentAt(0);
                      if (checkLibraryConflicts) {
                        this.assertSignatureNotStaticallyPresented(head.getSignature(),
                            head.getSourcePosition());
                      }
                      this.knowledgeBase.assertZ(this, struct);
                    }
                    break;
                    case FX: {
                      if (!this.processDirective(struct.getArgumentAt(0))) {
                        throw new ProlHaltExecutionException(2);
                      }
                    }
                    break;
                    default:
                      break;
                  }

                } else if (QUERY.equals(text)) {
                  final Term query = struct.getArgumentAt(0);
                  if (queryInteractor != null && queryInteractor.isQueryAllowed(this, query)) {
                    final Map<String, TermVar> variableMap = new LazyMap<>();
                    final AtomicInteger solutionCounter = new AtomicInteger();

                    final JProlChoicePoint thisGoal = this.makeChoicePoint(query);

                    boolean doFindNextSolution;
                    do {
                      variableMap.clear();
                      if (this.prove(thisGoal, variableMap)) {
                        doFindNextSolution = queryInteractor
                            .onQuerySuccess(this, query, variableMap,
                                solutionCounter.incrementAndGet());
                        if (!doFindNextSolution) {
                          throw new ProlHaltExecutionException("proving has been halted", 1,
                              sourcePosition);
                        }
                      } else {
                        queryInteractor.onQueryFail(this, query, solutionCounter.get());
                        doFindNextSolution = false;
                      }
                    } while (doFindNextSolution);
                  }
                } else {
                  if (checkLibraryConflicts) {
                    this.assertSignatureNotStaticallyPresented(struct.getSignature(),
                        struct.getSourcePosition());
                  }
                  this.knowledgeBase.assertZ(this, struct);
                }
              } else {
                if (checkLibraryConflicts) {
                  this.assertSignatureNotStaticallyPresented(struct.getSignature(),
                      struct.getSourcePosition());
                }
                this.knowledgeBase.assertZ(this, struct);
              }
            }
            break;
            default: {
              throw new ProlKnowledgeBaseException(
                  "Such element can't be saved at knowledge base [" + nextItem + ']');
            }
          }
        } catch (ProlChoicePointInterruptedException | ProlHaltExecutionException ex) {
          throw ex;
        } catch (ProlAbstractCatchableException ex) {
          final SourcePosition errorPosition = ex.getSourcePosition();

          String message = ex.getCause() == null ? ex.getMessage() : ex.getCause().getMessage();
          if (message == null) {
            message = ex.getClass().getSimpleName();
          }

          throw new PrologParserException(
              message,
              errorPosition.getLine(),
              errorPosition.getPosition(),
              ex
          );
        } catch (Exception ex) {
          throw new PrologParserException(
              ex.getCause() == null ? ex.getMessage() : ex.getCause().getMessage(),
              sourcePosition.getLine(), sourcePosition.getPosition(), ex);
        }
      } while (!this.isDisposed());
    }
  }

  private boolean prove(final JProlChoicePoint goalCp, final Map<String, TermVar> varTable) {
    final Term result = goalCp.prove();

    if (result != null && varTable != null) {
      result.variables().forEach(e -> varTable.put(e.getText(), e));
    }

    return result != null;
  }

  private boolean processDirective(final Term directive) {
    final JProlChoicePoint goal = this.makeChoicePoint(directive);
    return goal.prove() != null;
  }

  @Override
  public String toString() {
    return "ProlContext(" + this.contextId + ")[" + super.toString() + ']';
  }

  /**
   * Check that a guarded predicate allowed, a predicate like consult/1 or abolish/1 so mainly working with IO, threads and changing knowledge base.
   *
   * @param sourceLibrary      source library class where the predicate is defined
   * @param choicePoint        choice point where the predicate is called
   * @param predicateIndicator predicate indicator
   * @return true if allowed false otherwise
   * @since 3.0.0
   */
  public boolean isGuardPredicateAllowed(
      final Class<? extends AbstractJProlLibrary> sourceLibrary,
      final JProlChoicePoint choicePoint,
      final String predicateIndicator
  ) {
    return true;
  }

  /**
   * Make context copy.
   *
   * @param shareKnowledgeBase   if true then share the knowledge base with the new instance, make copy otherwise.
   * @param copyContextListeners make copy of context listeners
   * @return copy of the current context state
   * @since 3.0.0
   */
  public JProlContext copyInstance(
      final boolean shareKnowledgeBase,
      final boolean copyContextListeners
  ) {
    return new JProlContext(
        this,
        this.contextId + "::copy" + System.nanoTime(),
        this.currentFolder,
        shareKnowledgeBase ? this.knowledgeBase : this.knowledgeBase.makeCopy(),
        this.asyncTaskExecutorService.getSupplier(),
        this.systemFlags,
        copyContextListeners ? this.contextListeners : List.of(),
        this.ioProviders,
        this.dynamicSignatures.get(),
        this.triggers.isEmpty() ? emptyMap() : this.triggers,
        this.namedLocks,
        this.payloads,
        this.globalVariablesStore,
        this.libraries,
        this.librarySnapshot
    );
  }

  /**
   * Parser context that resolves operators from this engine context.
   *
   * @return the result
   */
  public ParserContext makeParserContext() {
    return this.parserContext;
  }

  @Override
  public void close() {
    this.dispose(this.isDisposeExecutorOnClose());
  }

  /**
   * Send asynchronous signal tp halt root context.
   */
  public void notifyHalt() {
    final JProlContext rootContext = this.findRootContext();
    if (!rootContext.isDisposed()) {
      new Thread(() -> {
        if (!rootContext.isDisposed()) {
          rootContext.dispose(rootContext.isDisposeExecutorOnHalt(this));
        }
      }, "halt-jprol-context-" + System.identityHashCode(rootContext)).start();
    }
  }

  /**
   * Find the root context for the context, if it is the root then it will be returned as the result.
   *
   * @return the root context, must not be null
   * @since 3.0.0
   */
  public JProlContext findRootContext() {
    JProlContext result = this;
    while (!result.isRootContext()) {
      result = result.getParentContext();
    }
    return result;
  }

  /**
   * Get the global variables store. Child contexts use the root store.
   *
   * @return internal name-term store if it was provided during context create
   * @since 3.0.0
   */
  public Optional<KeyValueTermStore> getGlobalVariablesStore() {
    return Optional.ofNullable(this.globalVariablesStore);
  }

  private static final class SharedLazyMap<K, V> {
    private final AtomicReference<Map<K, V>> ref = new AtomicReference<>();

    Map<K, V> getOrNull() {
      return this.ref.get();
    }

    Map<K, V> getOrCreate() {
      Map<K, V> map = this.ref.get();
      if (map == null) {
        final Map<K, V> created = new ConcurrentHashMap<>();
        if (this.ref.compareAndSet(null, created)) {
          map = created;
        } else {
          map = this.ref.get();
        }
      }
      return map;
    }
  }

  private static final class AsyncCoordinator {
    final Map<Long, CompletableFuture<Term>> tasks = new ConcurrentHashMap<>();
    final ReentrantLock lock = new ReentrantLock();
    final Condition condition = this.lock.newCondition();

    void signalAll() {
      this.lock.lock();
      try {
        this.condition.signalAll();
      } finally {
        this.lock.unlock();
      }
    }
  }

  private static final class AsyncTaskFuture extends CompletableFuture<Term> {
    private final Object runnerLock = new Object();
    private final JProlContext taskContext;
    private Thread runner;
    private boolean cancelledByCaller;

    private AsyncTaskFuture(final JProlContext taskContext) {
      this.taskContext = taskContext;
    }

    boolean attachRunner(final Thread thread) {
      synchronized (this.runnerLock) {
        if (this.cancelledByCaller || this.isDone()) {
          return false;
        }
        this.runner = thread;
        return true;
      }
    }

    void detachRunner() {
      synchronized (this.runnerLock) {
        if (this.runner != null) {
          this.runner = null;
          if (this.cancelledByCaller) {
            Thread.interrupted();
          }
        }
      }
    }

    @Override
    public boolean cancel(final boolean mayInterruptIfRunning) {
      final boolean cancelled = super.cancel(mayInterruptIfRunning);
      if (mayInterruptIfRunning) {
        this.taskContext.dispose();
        synchronized (this.runnerLock) {
          this.cancelledByCaller = true;
          if (this.runner != null) {
            this.runner.interrupt();
          }
        }
      }
      return cancelled;
    }
  }

  private static final class LibraryLookupSnapshot {
    static final LibraryLookupSnapshot EMPTY = new LibraryLookupSnapshot(
        emptyMap(),
        Set.of(),
        Set.of(),
        emptyMap(),
        Set.of(),
        false,
        false
    );
    private static final Map<Class<?>, LibraryClassMeta> CLASS_META_CACHE =
        new ConcurrentHashMap<>();
    final Map<String, PredicateInvoker> processors;
    final Set<String> zeroArityNames;
    final Set<String> staticSignatures;
    final Map<String, TermOperatorContainer> systemOperators;
    final Set<String> systemOperatorPrefixes;
    final boolean hasCustomProcessorHook;
    final boolean hasCustomZeroArityHook;

    private LibraryLookupSnapshot(
        final Map<String, PredicateInvoker> processors,
        final Set<String> zeroArityNames,
        final Set<String> staticSignatures,
        final Map<String, TermOperatorContainer> systemOperators,
        final Set<String> systemOperatorPrefixes,
        final boolean hasCustomProcessorHook,
        final boolean hasCustomZeroArityHook
    ) {
      this.processors = processors;
      this.zeroArityNames = zeroArityNames;
      this.staticSignatures = staticSignatures;
      this.systemOperators = systemOperators;
      this.systemOperatorPrefixes = systemOperatorPrefixes;
      this.hasCustomProcessorHook = hasCustomProcessorHook;
      this.hasCustomZeroArityHook = hasCustomZeroArityHook;
    }

    static LibraryLookupSnapshot build(final List<AbstractJProlLibrary> libraries) {
      if (libraries.isEmpty()) {
        return EMPTY;
      }
      final Map<String, PredicateInvoker> processors = new HashMap<>(128);
      final Set<String> zeroArity = new HashSet<>(32);
      final Set<String> staticSigs = new HashSet<>(160);
      final Map<String, TermOperatorContainer> operators = new HashMap<>(64);
      final Set<String> prefixes = new HashSet<>(96);
      boolean customProc = false;
      boolean customZero = false;

      for (int i = libraries.size() - 1; i >= 0; i--) {
        final AbstractJProlLibrary lib = libraries.get(i);
        final LibraryClassMeta meta = CLASS_META_CACHE.computeIfAbsent(
            lib.getClass(),
            cls -> LibraryClassMeta.inspect(lib)
        );
        customProc |= meta.overridesProcessorHook;
        customZero |= meta.overridesZeroArityHook;
        staticSigs.addAll(meta.staticSignatures);
        zeroArity.addAll(meta.zeroArityNames);
        prefixes.addAll(meta.operatorPrefixes);

        for (final String opName : meta.operatorNames) {
          final TermOperatorContainer container = lib.findSystemOperatorForName(opName);
          if (container != null) {
            operators.put(opName, container);
          }
        }
        for (final String normSig : meta.normalizedMethodSignatures) {
          final List<PredicateInvoker> invokers =
              lib.findAllPredicateInvokersForSignature(normSig);
          if (!invokers.isEmpty()) {
            processors.put(normSig, invokers.get(0));
          }
        }
      }

      return new LibraryLookupSnapshot(
          processors,
          zeroArity,
          staticSigs,
          operators,
          prefixes,
          customProc,
          customZero
      );
    }

    private static boolean overridesHook(final Class<?> libraryClass, final String methodName) {
      Class<?> cursor = libraryClass;
      while (cursor != null && cursor != AbstractJProlLibrary.class) {
        for (final Method method : cursor.getDeclaredMethods()) {
          if (method.getName().equals(methodName) && method.getParameterCount() == 1
              && method.getParameterTypes()[0] == String.class) {
            return true;
          }
        }
        cursor = cursor.getSuperclass();
      }
      return false;
    }

    private static final class LibraryClassMeta {
      final boolean overridesProcessorHook;
      final boolean overridesZeroArityHook;
      final Set<String> staticSignatures;
      final Set<String> zeroArityNames;
      final List<String> normalizedMethodSignatures;
      final List<String> operatorNames;
      final Set<String> operatorPrefixes;

      private LibraryClassMeta(
          final boolean overridesProcessorHook,
          final boolean overridesZeroArityHook,
          final Set<String> staticSignatures,
          final Set<String> zeroArityNames,
          final List<String> normalizedMethodSignatures,
          final List<String> operatorNames,
          final Set<String> operatorPrefixes
      ) {
        this.overridesProcessorHook = overridesProcessorHook;
        this.overridesZeroArityHook = overridesZeroArityHook;
        this.staticSignatures = staticSignatures;
        this.zeroArityNames = zeroArityNames;
        this.normalizedMethodSignatures = normalizedMethodSignatures;
        this.operatorNames = operatorNames;
        this.operatorPrefixes = operatorPrefixes;
      }

      static LibraryClassMeta inspect(final AbstractJProlLibrary sample) {
        final Class<?> cls = sample.getClass();
        final boolean customProc = overridesHook(cls, "onBeforeFindPredicateProcessor");
        final boolean customZero = overridesHook(cls, "onBeforeHasZeroArityPredicate");
        final Set<String> staticSigs = new HashSet<>();
        final Set<String> zeroArity = new HashSet<>();
        final Set<String> methodSigs = new HashSet<>();
        final List<String> opNames = new ArrayList<>();
        final Set<String> opPrefixes = new HashSet<>();

        try (final CloseableIterator<TermOperator> opIt = sample.makeOperatorIterator()) {
          while (opIt.hasNext()) {
            final String opName = opIt.next().getText();
            if (opPrefixes.add(opName) || !opNames.contains(opName)) {
              if (!opNames.contains(opName)) {
                opNames.add(opName);
              }
              for (int len = 1; len <= opName.length(); len++) {
                opPrefixes.add(opName.substring(0, len));
              }
            }
          }
        } catch (IOException ex) {
          throw new RuntimeIOException(ex);
        }

        for (final JProlPredicate pred : sample.findAllJProlPredicates()) {
          collectSig(sample, pred.signature(), staticSigs, zeroArity, methodSigs);
          for (final String syn : pred.synonyms()) {
            collectSig(sample, syn, staticSigs, zeroArity, methodSigs);
          }
        }

        return new LibraryClassMeta(
            customProc,
            customZero,
            staticSigs,
            zeroArity,
            List.copyOf(methodSigs),
            List.copyOf(opNames),
            opPrefixes
        );
      }

      private static void collectSig(
          final AbstractJProlLibrary sample,
          final String rawSig,
          final Set<String> staticSigs,
          final Set<String> zeroArity,
          final Set<String> methodSigs
      ) {
        staticSigs.add(rawSig);
        final ProlPair<String, Integer> parsed = ProlUtils.parseSignaturePair(rawSig);
        final String norm = parsed.getLeft() + '/' + parsed.getRight();
        staticSigs.add(norm);
        if (!sample.findAllPredicateInvokersForSignature(norm).isEmpty()) {
          methodSigs.add(norm);
          if (parsed.getRight() == 0) {
            zeroArity.add(parsed.getLeft());
          }
        }
      }
    }
  }

  private static final class JProlNamedLock {
    private final ReentrantLock state = new ReentrantLock();
    private final Condition available = this.state.newCondition();
    private Thread owner;
    private int holds;
    private boolean abandoned;

    public void acquire() throws InterruptedException {
      this.state.lockInterruptibly();
      try {
        final Thread current = Thread.currentThread();
        while (!this.abandoned && this.owner != null && this.owner != current) {
          this.available.await();
        }
        if (this.abandoned && this.owner != current) {
          throw new InterruptedException("Locker is abandoned");
        }
        this.owner = current;
        this.holds++;
      } finally {
        this.state.unlock();
      }
    }

    public void release() {
      this.state.lock();
      try {
        if (this.owner != Thread.currentThread() || this.holds == 0) {
          throw new NamedLockOwnerException("Current thread does not own the locker");
        }
        this.holds--;
        if (this.holds == 0) {
          this.owner = null;
          this.available.signalAll();
        }
      } finally {
        this.state.unlock();
      }
    }

    public boolean tryAcquire() {
      this.state.lock();
      try {
        final Thread current = Thread.currentThread();
        if (this.abandoned && this.owner != current) {
          return false;
        }
        if (this.owner != null && this.owner != current) {
          return false;
        }
        this.owner = current;
        this.holds++;
        return true;
      } finally {
        this.state.unlock();
      }
    }

    public void abandon() {
      this.state.lock();
      try {
        this.abandoned = true;
        this.available.signalAll();
      } finally {
        this.state.unlock();
      }
    }
  }
}
