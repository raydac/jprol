![JPROL logo](art/github_logo.png)
[![License Apache 2.0](https://img.shields.io/badge/license-Apache%20License%202.0-green.svg)](http://www.apache.org/licenses/LICENSE-2.0)
[![Maven central](https://img.shields.io/badge/Maven%20central-4.0.1-green.svg)](http://search.maven.org/#artifactdetails|com.igormaznitsa|jprol-core|4.0.1|jar)
[![Java 11+](https://img.shields.io/badge/java-11%2b-green.svg)](https://bell-sw.com/pages/downloads/#jdk-25-lts)

[![Arthur's acres sanctuary donation](art/arthur_sanctuary_banner.png)](https://www.arthursacresanimalsanctuary.org/donate)

> [!CAUTION]
> JProl is an embeddable Prolog **interpreter**. It is not a compiler and it is not a WAM. It started as a way to learn Prolog, and it is still the engine I embed in production programs.

# What it is

JProl runs Edinburgh-style Prolog inside a Java program. You consult clauses, prove a goal, and read the variables. A Java method can also be a Prolog predicate, so the program can call back into your code.

It needs JDK 11 or newer and stays compatible with Android API 32. The current release is **4.0.1**.

# History

I collected computer books from childhood. In 1990 I bought Ivan Bratko's *Prolog Programming for Artificial Intelligence* and did not read it for about twenty years. In 2009 I finally did, and I wrote this engine to learn the language properly.

In 2014 [Yuki Katsura](http://iprolog.appstor.io/) made an iPad version. The original Java project was one block with a GUI editor inside it. Later it was split into the engine and the editor. The Prolog tokenizer was extracted again into [java-prolog-parser](https://github.com/raydac/java-prolog-parser), because a parser is useful on its own. `jprol-core` still depends on it, so you do not add that dependency yourself.

![GUI editor](https://github.com/raydac/jprol/blob/master/jprolguieditor.png)

# Add it to a project

| Module | Use it when |
| --- | --- |
| `jprol-core` | You want the engine |
| `jprol-jsr223` | You want `javax.script` (`ScriptEngineManager`) |
| `jprol-lib-extra` | You want the JSON, HTTP, regex, and string libraries |
| `jprol-gui` | You want the desktop editor. Download a build from the [release page](https://github.com/raydac/jprol/releases/latest) |

```xml
<dependency>
    <groupId>com.igormaznitsa</groupId>
    <artifactId>jprol-core</artifactId>
    <version>4.0.1</version>
</dependency>
```

A context always loads the bootstrap library (`true/0`, `fail/0`, flags, and the cut). Everything else is a library you pass in. `JProlCoreLibrary` is the one most programs want. These stay separate, and you add one only when the program uses it:

- `JProlCoreGuardedLibrary` for predicates that must be allowed by a guard
- `JProlIoLibrary` for `write/1`, `read/1`, `format/2`, and `time/1`
- `JProlThreadLibrary` for `fork/1`, `async/1`, `lock/1`, and `waitasync/0`

# Call Prolog from Java

Create a context, consult the clauses, then prove a goal until `prove()` returns `null`. This is the eight-queens puzzle. Against 4.0.1 it prints all 92 solutions.

```java
import com.igormaznitsa.jprol.data.Term;
import com.igormaznitsa.jprol.libs.JProlCoreLibrary;
import com.igormaznitsa.jprol.logic.JProlChoicePoint;
import com.igormaznitsa.jprol.logic.JProlContext;

try (JProlContext context = new JProlContext("queens", new JProlCoreLibrary())) {
    context.consult(
        "solution([]).\n"
        + "solution([X/Y|Others]) :- solution(Others), inlist(Y,[1,2,3,4,5,6,7,8]), notattack(X/Y,Others).\n"
        + "notattack(_,[]).\n"
        + "notattack(X/Y,[X1/Y1|Others]) :- Y=\\=Y1, Y1-Y=\\=X1-X, Y1-Y=\\=X-X1, notattack(X/Y,Others).\n"
        + "inlist(Item,[Item|_]).\n"
        + "inlist(Item,[_|Rest]) :- inlist(Item,Rest).\n");

    JProlChoicePoint goal = context.makeChoicePoint(
        "solution([1/Y1,2/Y2,3/Y3,4/Y4,5/Y5,6/Y6,7/Y7,8/Y8]), Res=[Y1,Y2,Y3,Y4,Y5,Y6,Y7,Y8].");

    while (goal.prove() != null) {
        Term solution = goal.findVar("Res").orElseThrow().getValue();
        System.out.println(solution.toSrcString());
    }
}
```

`consult` accepts a `String` or a `Reader`. `makeChoicePoint` accepts the goal text without `?-`. `findVar` returns the named variable from that solution. Close the context when you are done. `JProlContext` is `AutoCloseable`.

A context is not confined to the thread that created it. `async/1` and `fork/1` prove on a copy made before the task starts.

# Add your own predicates

Subclass `AbstractJProlLibrary`. A public method becomes a predicate when it carries `@JProlPredicate` and takes `(JProlChoicePoint, TermStruct)`.

- Return `boolean` to succeed or fail. Unify output arguments yourself.
- Return `void` to succeed after the call.
- Return `Term` and set `evaluable = true` when the predicate is used by `is/2`. The core library implements `<</2` that way.
- `determined = true` means the predicate has no further answers.
- `validate` is checked only while the `verify` flag is true, which is the default. A mode is `+` (instantiated), `-` (output), `?` (either), `++` (ground), `:` (a goal), or `@` (not instantiated further). A type is `atom`, `number`, `integer`, `list`, `callable`, `evaluable`, and the other names in `ValidateType`.

```java
import com.igormaznitsa.jprol.annotations.JProlPredicate;
import com.igormaznitsa.jprol.data.Term;
import com.igormaznitsa.jprol.data.TermStruct;
import com.igormaznitsa.jprol.data.Terms;
import com.igormaznitsa.jprol.libs.AbstractJProlLibrary;
import com.igormaznitsa.jprol.logic.JProlChoicePoint;

public final class GreetingLibrary extends AbstractJProlLibrary {

    public GreetingLibrary() {
        super("greeting-lib");
    }

    @JProlPredicate(signature = "greet/2", validate = "+atom,-atom", determined = true,
        reference = "Bind a greeting atom for a name")
    public boolean greet(final JProlChoicePoint goal, final TermStruct predicate) {
        Term name = predicate.getArgumentAt(0).tryGround();
        Term greeting = predicate.getArgumentAt(1).tryGround();
        return greeting.unifyWith(Terms.newAtom("hello_" + name.getText()));
    }
}
```

Pass the library next to the core library:

```java
try (JProlContext context = new JProlContext("app", new JProlCoreLibrary(), new GreetingLibrary())) {
    JProlChoicePoint goal = context.makeChoicePoint("greet(world, G).");
    if (goal.prove() != null) {
        System.out.println(goal.findVar("G").orElseThrow().getValue().getText());
    }
}
```

Put Prolog clauses on the library class with `@JProlConsultText` when the rules should load together with the Java predicates. Operators declared with `@JProlOperator` load the same way. The [Conway's Life example](/examples/java/jprol-example-life/src/main/java/com/igormaznitsa/jprol/example/life/LifeLibrary.java) is a full library: the colony rules are Prolog, and the field is a set of Java predicates.

# Flags

`set_prolog_flag/2` and `current_prolog_flag/2` read and write the flags below.

Read-only:

- `address_bits` is the JVM bitness, usually 32 or 64
- `os` is `os.name`
- `arch` is `os.arch`
- `bounded` is `true`. Integers stay inside `min_integer` and `max_integer`
- `dialect` is `jprol`
- `gc` is `false`. The flag is there for compatibility with other Prologs
- `max_arity` is `Integer.MAX_VALUE`
- `max_integer` is `Long.MAX_VALUE` and `min_integer` is `Long.MIN_VALUE`
- `cpu_count` is `Runtime.availableProcessors()`
- `home` is `user.home`
- `version_data` is the structure `jprol(Major, Minor, Patch)`

Writable:

- `trace` is `false`. Turn it on to trace call, exit, redo, and fail
- `encoding` is `UTF-8`
- `max_prove_stack_depth` is `10000`. The value must be greater than zero
- `unknown` is `error`. Also `fail` or `warning`, for a call to a predicate that is not defined
- `verify` is `true`. Library predicates check `validate` before they run
- `share_knowledge_base` is `false`. A child context then keeps its own knowledge base
- `allow_library_signarute_conflict` is `false`. The atom is spelled that way. Set it to `true` to allow a dynamic predicate whose signature is already provided by a library

# Several threads

Add `JProlThreadLibrary` before using these predicates.

- `fork/1` takes a list of goals and proves each one on its own task
- `async/1` starts one goal on a copy of the context
- `waitasync/0` blocks until those tasks finish. Call it from the root goal. `waitasync/1` takes a timeout in milliseconds
- `lock/1` is a named reentrant mutex. The same thread can acquire it more than once
- `unlock/1` releases one acquisition. It fails when this thread does not own the lock
- `trylock/1` acquires the lock or fails at once
- Disposing the root context wakes threads blocked in `lock/1`

# Java Scripting API (JSR-223)

`jprol-jsr223` registers a `ScriptEngine` under the name `jprol` and the MIME type `application/jprol`. The engine brings `JProlCoreLibrary` with it. File extensions are `pl`, `prl`, `pro`, and `prolog`.

```xml
<dependency>
    <groupId>com.igormaznitsa</groupId>
    <artifactId>jprol-jsr223</artifactId>
    <version>4.0.1</version>
</dependency>
```

A query starts with `?-`. Bindings supply the input variables and receive the output ones. `eval` returns `true` when the query succeeds.

```java
ScriptEngine engine = new ScriptEngineManager().getEngineByName("jprol");
engine.eval("mul(A,B,Y) :- Y is A * B.");
Bindings bindings = new SimpleBindings();
bindings.put("X", 5);
bindings.put("Y", 6);
boolean proved = (boolean) engine.eval("?- mul(X,Y,Z).", bindings);
// proved is true, and bindings.get("Z") is 30L
```

`JProlScriptEngine` can also consult and collect every solution. `proveAll` takes the goal without `?-`.

```java
JProlScriptEngine engine = (JProlScriptEngine) new ScriptEngineManager()
    .getEngineByMimeType("application/jprol");
engine.consult("mul(A,B,Y) :- Y is A * B.");
List<Map<String, Object>> results = engine.proveAll("mul(5,6,Z).");
// one map, and its "Z" is 30L
```

# GUI editor

The editor is a small desktop program for trying scripts, including graphics. It is a learning tool, not a full debugger. Builds for several operating systems, with and without an embedded JDK, are on the [release page](https://github.com/raydac/jprol/releases/latest).

The editor loads the core, guarded, thread, IO, string, JSON, regex, HTTP, and graphics libraries. This Koch snowflake uses those graphics predicates.

```prolog
kochsnowflake(N,L) :- settitle('Koch snowflake'), brushcolor(white), graphics(300,300), pencolor(red), time((fractal(N,30,80,L,0,X1,Y1), fractal(N,X1,Y1,L,2.0943951024,X2,Y2), fractal(N,X2,Y2,L,4.1887902048,_,_))).

fractal(0,X,Y,L,A,XN,YN):- !, XN is X+L*cos(A), YN is Y+L*sin(A), XX is round(X),XXN is round(XN), YY is round(Y),YYN is round(YN), plot(XX,YY,XXN,YYN).
fractal(I,X,Y,L,A,XN,YN):- II is I-1, LL is L/3, A2 is A-1.0471975512, A3 is A+1.0471975512, fractal(II,X,Y,LL,A,X1,Y1), fractal(II,X1,Y1,LL,A2,X2,Y2), fractal(II,X2,Y2,LL,A3,X3,Y3), fractal(II,X3,Y3,LL,A,XN,YN).

?-kochsnowflake(5,300).
```

![Koch snowflake](https://github.com/raydac/jprol/blob/master/jprolgui.png)

The same graphics surface can be driven from several threads. `fork/1` is the thread library. `graphics/2`, `pencolor/1`, and `dot/2` are the editor.

```prolog
threadRed(P) :- for(_, 0, P), rnd(500, X), rnd(400, Y), lock(gfx), pencolor(red), dot(X, Y), unlock(gfx), fail.
threadGreen(P) :- for(_, 0, P), rnd(500, X), rnd(400, Y), lock(gfx), pencolor(green), dot(X, Y), unlock(gfx), fail.
threadBlue(P) :- for(_, 0, P), rnd(500, X), rnd(400, Y), lock(gfx), pencolor(blue), dot(X, Y), unlock(gfx), fail.

?- P = 1000000, time((graphics(500,400), fork([threadRed(P), threadGreen(P), threadBlue(P)]))).
```

[Conway's Life](/examples/java/jprol-example-life/src/main/java/com/igormaznitsa/jprol/example/life/LifeLibrary.java) is the example of the other direction: a Java application whose rules stay in Prolog.

![Conway's Life](/art/jprol-example-life.png)

# This release

**4.0.1 (2026-11-28)** proves faster, uses less memory per context and choice point, and collects `findall/3`, `bagof/3`, and `setof/3` with less copying. `asserta/1` and `assertz/1` keep asserted variable values across the caller's backtracking. Copied contexts, including `async/1` and `fork/1`, keep library override order. The full list is in [changelog.txt](changelog.txt).
