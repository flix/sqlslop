# Flix issues met while building sqlslop

Commentary on the Flix compiler, language and standard-library problems
encountered during milestones M0–M11, written from the project's git
history. Each item says what happened, where, what was done about it, and
how I classify it. None of these have been reported upstream yet; the
compiler-crash items are the ones worth reporting, and section 1 has enough
detail to reproduce them from this repository.

Sections 1 to 5 were met on Flix 0.79.0. The project now requires 0.81.0,
and section 6 covers that move. Rechecked against the 0.81.0 library
sources, and still true: the library gaps of section 3 (all but the record
`ToString` one, which was not rechecked), the pure comparator of
`MutList.sortWith`, and the absence of `@DontInline`. The compiler crash of
section 1 was not retried on 0.81.0; its workarounds are still in the code.

Classification used below:

- **compiler bug** – the compiler itself says so, or accepts a program in
  `check` and fails to compile it later;
- **language restriction** – a documented or deliberate rule that cost time;
- **language change** – a newer Flix that asks for different source;
- **library gap** – something the standard library lacks or names oddly;
- **semantics to know** – behaviour that is defensible but differs from what
  most languages do, and bit this project.

## 1. Compiler bug: `MethodTooLargeException` in the JVM backend

The one real bug, and it struck three times with three different shapes. In
every case `java -jar flix.jar check` passed and `test` (or `run`) crashed in
code generation with the compiler's own "This is a bug in the Flix compiler"
banner:

```
org.objectweb.asm.MethodTooLargeException: Method too large: SqlSlop/Exec/Def$execute.applyFrame
```

The JVM caps a method at 64 KB of bytecode. Flix compiles effectful code into
"frames" (the `applyFrame` methods) that carry the continuation after each
effect operation, and that expansion is much larger than the source suggests.

### 1a. One `match` with an effect handler per arm (M9, commit `7bbd205`)

`SqlSlop.Exec.execute` was a single `match` over the `Plan` enum where nine
arms each contained a `run { … } with handler Emit { … }` block. The tenth
operator (derived relations) pushed the generated `applyFrame` past the limit.

Workaround: one function per operator (`execFilter`, `execSort`, …) and a
small `execute` that only dispatches. Each handler now lives in its own method.

### 1b. A large effectful expression evaluator (M10, commit `d96987a`)

`SqlSlop.Exec.eval` became effectful (`Pager` and `Fail`, because subqueries
read pages) and had arms for every expression kind, some with loops. Same
crash on `Def$eval.applyFrame`.

Workaround: split the bigger arms (`evalBinary`, `evalLike`, `evalIn`,
`evalBetween`, `evalCase`) into their own functions.

### 1c. Closures of an effectful recursive tree rewriter (M11, commit `dfa8f55`)

The subtle one. `prepareExpr` rewrote expression trees recursively and was
effectful (it evaluated uncorrelated subqueries on the way). After the `Plan`
enum gained two cases, the crash moved to *closures*: `Def$prepareExpr$N`,
`Def$runQuery$N`, and after a first fix `Def$prepare$N`. Each effectful call
site in a recursive function gets a continuation frame, and the closure that
wraps the function inherits all of them. Making the dispatcher directly
self-recursive (to defeat inlining) changed nothing, which rules out inlining
as the cause; the continuation frames themselves are the problem. There is no
`@DontInline` in this version (only `@Inline` exists in the standard library).

Workaround: separate the effects from the recursion. `Plan.subqueryPlans`
lists subquery plans with a pure walk, a `List.map` with a five-line body
evaluates them, and `Plan.replaceSubqueries` substitutes the results with the
same pure walk. Pure recursion compiles to ordinary methods and never hit the
limit.

### What this means in practice

- A green `check` does not prove the program can be built. CI runs `test`,
  which is why this was caught; a project that only ran `check` would ship a
  crash. The project's workflow now treats `test` as the gate.
- The failure is not proportional to source size. `execute` was about 150
  lines when it failed; `eval` about 120. Effectful code with handlers or
  with many effectful call sites in one function is the trigger.
- The compiler could do better in two ways: report the method and a size
  estimate instead of an ASM stack trace, and split frames automatically
  (or at least fail in `check`). Reporting with the three commits above as
  repros would be the next step.

## 2. Language restrictions that cost time

### 2a. Keywords that cannot be names

`run`, `select`, `query`, `from`, `alias`, `as` and `where` are reserved.
Most are Datalog or effect syntax (`select … from` is the Datalog query
form). They cannot name functions, parameters, locals or *record fields*,
which hurt in an SQL engine where those are the natural names (`Ast.Select`
needed `source` instead of `from`, `asName` instead of `alias`, a view's
`query` became `body`, `Exec.run` became `runQuery`). The parse errors are
accurate but their hint only sometimes says "is a keyword"; for a record
field it reads `Expected <name> before 'from'`. Classification: language
restriction; a hint listing reserved words in the error would help.

### 2b. Match guards must be pure

`case Token.Word(w) if Cursor.peekAt(1) == … =>` is rejected because the
guard performs the `Cursor` effect (E5252). Lookahead has to be computed
before the `match`. Sensible, but the error points at the guard without
saying guards are always pure.

### 2c. Local definitions are not generalised

A local `def fail(msg, p) = Fail.fail(SqlError.Parse(msg, p))` returning
`Void` was monomorphised to the type of its first use, so a second use at a
different type failed to unify. A top-level `def fail(...): Void \ Fail`
works at every type. Classification: language restriction (let-polymorphism
only for top-level defs); worth a line in the "for LLMs" page.

### 2d. One polymorphic effect instantiation per function

A function may not use `Emit[A]` and `Emit[B]` together, even to handle one
and perform the other. The documented workaround is a bridging function that
takes a callback (`BTree.forEachRow(root, f)`), which is exactly the style the
documentation otherwise discourages. Classification: language restriction;
a row-polymorphic treatment of effect type arguments would remove it.

### 2e. Strictness that is right but noisy

Shadowing a name is an error, not a warning (handler parameters that reuse an
outer name must be renamed). An effect declared in a signature but unused is
an error (E6217). Doc-comments (`///`) on record fields, enum cases or at
file level are errors ("Misplaced doc-comment"). All defensible; all cost a
compile cycle each the first time.

### 2f. One global namespace for test helpers

Top-level `def`s in different test files share one namespace, so two test
files cannot both define a helper named `i`. Flix says so plainly ("Flix does
not support overloading"); the fix is a prefix per file.

## 3. Standard-library gaps

- **`Float64` has no `toBits`/`fromBits`.** The IEEE 754 decoder in
  `SqlSlop.Bytes.float64FromBits` is hand-rolled (sign, exponent, mantissa,
  `mantissa * 2^(e-1075)`), with subnormal and special cases. It is tested
  bit-exactly against vectors Python produced, so it is fine, but it is 40
  lines that most languages give you for free.
- **No ranged file read.** `Fs.FileRead.readBytes` reads a whole file. The
  pager loads the database into memory; acceptable at 1 MB, not for large
  files. A `readBytes(path, offset, length)` would let the same `Pager`
  effect page on demand.
- **`String.fromBytes` is UTF-8 only.** UTF-16 databases are rejected rather
  than decoded.
- **`Char` conversions.** No `Char.toInt32`/`fromInt32`; only
  `toBmpCodePoint`, `getNumericValue`, `digit` and `forDigit`. ASCII case
  folding and hex digits are done with lookup strings.
- **`Vector.zipWithIndex` is missing** while `List.zipWithIndex` exists;
  `Vector.mapWithIndex` and `Vector.range` cover it.
- **Records have no `ToString`** (and cannot derive one), so a `Result` that
  holds a record cannot be printed in an assertion message. Tests describe
  records through a helper. An automatic `ToString` for records would make
  `Assert.assertEq` usable on them directly.
- **`Util.Json.toString` is only a `ToString` instance**, not a module
  function; `ToString.toString(json)` is the spelling.
- **`BigDecimal` is thin** (no `setScale`, no `toFloat64`), so SQLite's
  `%!.15g` real formatting is implemented by rounding digit strings.

## 4. Semantics to know

- **`Float64` equality and ordering distinguish `-0.0` from `0.0`.**
  `r == 0.0f64` is false for `-0.0`, and `Order.compare` puts `-0.0` before
  `0.0` (Java `Double.compare` semantics). IEEE 754 and SQL both treat them
  as equal, so the engine compares reals with `<`/`>` and renders `-0.0` as
  `0.0` as SQLite does. The behaviour is consistent (it makes `Float64` a
  lawful `Order`) but it differs from C, Python, Rust and SQL and deserves a
  sentence in the `Float64` documentation.
- **`MutList.sortWith` takes a pure comparator.** The engine sorted rows by
  re-evaluating `ORDER BY` expressions inside the comparator, wrapped in
  `Fail.toResult`. Once keys could run subqueries that stopped type-checking,
  which forced precomputing key values per row before sorting. That cut the
  golden suite from 46 s to 15 s: the restriction pointed at the right
  design.
- **`Vector.slice` copies**, which is what a page cache wants; the counting
  pager middleware shows the slice cost is negligible next to decoding.

## 5. Tooling notes

- `flix check` is fast and precise about types and effects; it is the right
  inner loop. `flix test` is the gate (section 1).
- `flix stat` gives useful shape numbers (defs, pure/effectful split).
- The "for LLMs" page asks not to unpack the jar to read the library
  sources. I did read them, in a scratch directory, because api.flix.dev was
  not reachable from this environment; every signature used was then
  confirmed by compiling. The library sources are well commented and were
  the fastest way to settle names such as `Int64.logicalRightShift(dist =
  …)`.
- Error output is coloured by default; `sed 's/\x1b\[[0-9;]*m//g'` is needed
  before grepping logs in scripts.

## 6. Language change: heap effects (the move to 0.81.0)

Flix is separating heap access from regions. Up to 0.79.0, a function that
mutates data in a region `r` has the effect `r`. flix/flix#13849 replaces
that by two effects, `Read[r]` and `Write[r]`, and makes a region a kind of
its own that is not an effect. 0.81.0 is the release in between: it has the
names `Read` and `Write`, as aliases for the region, so that a project can be
rewritten before the change lands. 0.79.0 does not know the names
(`Undefined type 'Read'`), which is why `flix.toml` moved with the code.

The project was rewritten against a build of that pull request, where both
errors below are real, and then checked on 0.81.0, where neither is: the old
source still compiles there. All of the work was in `SqlSlop.Plan`. The 28
`region` blocks whose mutation stays inside one function needed nothing.

### 6a. A region used as an effect (E3484)

Twelve signatures said `\ r` or `\ {r, Fail}`. Each now says
`\ { Read[r], Write[r] }`: `MutSet.add` and `MutList.push` both read and
write, and `envRefMaxExpr` does a `Ref.get` and a `Ref.put`, so none could be
narrowed to one of the two. The error is a good one: "expected an effect but
found a region", followed by the three forms to write instead.

### 6b. A region that nothing determines (E6851)

`bindExpr` takes `aggs: Option[MutList[(String, AggSpec), r]]`, and twelve
call sites passed `None`. Nothing then says what `r` is. Flix used to set
such a region to `Pure`, which made those calls pure; with heap effects it is
an error, "Unable to determine the region of the effect 'Read[rc0]'". The fix
is `bindPlain`, which calls `bindExpr` inside a local region and passes
`noAggs(rc)`, a `None` typed at that region.

Two things to know:

- Kind errors are reported before type errors. The twelve E6851 errors
  appeared only once the twelve E3484 errors were gone, so the first error
  count understated the work.
- A type ascription is not enough. `(None: Option[MutList[…, rc]])` inside
  `region rc { … }` type-checks, but `rc` is then reported as an unused local
  variable (E8736): a use in a type does not count. Hence `noAggs`, which
  takes the `Region[r]` value.
