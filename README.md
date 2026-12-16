# The Plasm Compiler

Experimental, compiled, strongly-typed, functional, system programming language that inherits memory regions and algebraic effects ideas, focused on dev experience, extensibility and transparency.

Mainly inspired by [Rust](https://github.com/rust-lang/rust)'s type system, [Verona](https://github.com/microsoft/verona)'s and [Pony](https://github.com/ponylang/ponyc)'s memory management systems, [Python](https://github.com/python/cpython)'s simplicity, [Koka](https://github.com/koka-lang/koka)'s effect system, and [Zig](https://github.com/ziglang/zig)'s comptime and linking.

### Core Innovative Features

> [!NOTE]
> To keep the barrier to entry low, this document includes academic citations and terminology references. These are intentionally provided to help developers easily familiarize themselves with any unfamiliar computer science paradigms and understand the theoretical foundations behind Plasm's design.

* **Compiler Extensions System** - The compiler is not a monolith, but an open pipeline under orchestrator control. Written entirely in Plasm, extensions can seamlessly replace core frontend stages (like lexers and parsers), introduce domain-specific memory models, or execute compile-time side effects (e.g., CI/CD integrations). Developers can install these external optimization passes, linters, or custom syntactic rules as simply as adding a standard library dependency.
* **Linear Algebraic Effects**<a href="#ref-1"><sup>[1]</sup></a> - A way to abstract asynchronous programming, system calls, RPCs, generators and other side effects via formal effect handlers<a href="#ref-2"><sup>[2]</sup></a> with zero-cost abstractions to solve the Colored Functions Problem<a href="#ref-3"><sup>[3]</sup></a> and the Untracked Effects Problem.
* **Pluggable Memory Management** (backed by Region-based Isolation<a href="#ref-4"><sup>[4]</sup></a> and Reference Capabilities<a href="#ref-5"><sup>[5]</sup></a><a href="#ref-6"><sup>[6]</sup></a><a href="#ref-7"><sup>[7]</sup></a>) - This allows developers to abstract the memory management paradigm or mix multiple strategies simultaneously without compromising safety. Whether enforcing a strict borrow checker with an ownership model, utilizing automatic ARC/RC for shared state, or deploying a localized garbage collector.
* **Advanced IDE Integration** - Integration beyond the standard LSP<a href="#ref-8"><sup>[8]</sup></a>. Developers can instantly inspect all intermediate compilation stages and representations (including desugared syntax, HIR, MIR, LLVM IR, and the emitted assembly) directly within their IDE to understand exactly how their code is being transformed. See the [VS Code extension repository](https://github.com/plasm-lang/vs-code-extension) for more.
* **Compile-Time Meta Programming** - Leverage native syntax to generate code without special DSLs<a href="#ref-9"><sup>[9]</sup></a> (like macros) as well as to access typed metainformation about arbitrary AST nodes during compile-time.

### Design Philosophy

* **Extensibility** - The compiler and language tooling must adapt to the developer's domain, rather than forcing the developer to work around a monolithic black box. Every stage of the compilation pipeline is designed to be an accessible, modular, and replaceable component, empowering engineers to tailor the language semantics to their specific needs.
* **Transparency** - The compilation pipeline must be fully observable and predictable. The language design strictly prohibits "hidden magic": every transformation, such as syntactic desugaring or optimization passes, must be auditable. The compiler guarantees explicit, traceable causality for all actions and errors, eliminating opaque failures (like unexplainable segmentation faults<a href="#ref-10"><sup>[10]</sup></a>) in favor of graceful, highly contextual diagnostics.
* **Readability** - The syntax prioritizes clear intent over extreme brevity. Plasm rejects convoluted, nested declarations (such as the C spiral rule) in favor of linear, straightforward constructs. The goal is simple: an engineer unfamiliar with Plasm should be able to read and understand the logic of a codebase without reading a manual first. Syntactic abbreviations are allowed, but they are strictly limited so they never compromise clarity for an outside observer.
* **One-Way Designability** - There should be exactly one canonical way to express a specific logic or declare a construct. Plasm actively avoids the syntactic fragmentation found in languages like C++, where a single operation can be written in multiple equivalent forms. If multiple approaches must exist for different contexts, the distinction is unambiguous and strictly enforced by the default linter, ensuring a uniform, highly predictable codebase across the entire ecosystem.
* **Runtime Performance & Safety > Compilation Time** - The quality of the final executable is paramount. Plasm explicitly prioritizes aggressive optimization passes and exhaustive compile-time verification over rapid build times. While fast development iteration is fully supported through stripped-down debug profiles, production builds will never sacrifice execution speed or safety just to compile faster. This establishes a definitive architectural priority: if a heavy compiler pass prevents a runtime bug or extracts maximum performance, it is always worth the wait.

> #### References and Terms
> 1.  <a id="ref-1"></a> D. Leijen. "Koka: Programming with Row Polymorphic Effect Types" in Electronic Proceedings in Theoretical Computer Science, vol. 153, pp. 100–126, 2014. DOI: [10.48550/arXiv.1406.2061](https://doi.org/10.48550/arXiv.1406.2061)
> 2.  <a id="ref-2"></a> M. Plotkin, "Handlers of Algebraic Effects" in Programming Languages and Systems, 2009, pp. 80–94. DOI: [10.1007/978-3-642-00590-9_7](https://doi.org/10.1007/978-3-642-00590-9_7).
> 3.  <a id="ref-3"></a> Nystrom, R. "What color is your function?" in Stuff with Stuff, 2015, https://journal.stuffwithstuff.com/2015/02/01/what-color-is-your-function
> 4.  <a id="ref-4"></a> Grossman, D., et al. "Region-based memory management in cyclone" in SIGPLAN Not., vol. 37, no. 5, pp. 282–293, 2002. DOI: [10.1145/543552.512563](https://doi.org/10.1145/543552.512563).
> 5.  <a id="ref-5"></a> P. Wadler, "Linear types can change the world!" in Programming concepts and methods, 1990, pp. 5.
> 6.  <a id="ref-6"></a> Arvidsson, E., et al. "Reference Capabilities for Flexible Memory Management" in Proc. ACM Program. Lang., vol. 7, no. OOPSLA2, 2023. DOI: [10.1145/3622846](https://doi.org/10.1145/3622846).
> 7.  <a id="ref-7"></a> Clebsch, S., et al, "Deny capabilities for safe, fast actors" in Proceedings of the 5th International Workshop on Programming Based on Actors, Agents, and Decentralized Control, 2015, pp. 1–12. DOI: [10.1145/2824815.2824816](https://doi.org/10.1145/2824815.2824816).
> 8.  <a id="ref-8"></a> "Language Server Protocol" in Wikipedia, 2026, https://en.wikipedia.org/wiki/Language_Server_Protocol
> 9.  <a id="ref-9"></a> "Domain-specific language" in Wikipedia, 2026, https://en.wikipedia.org/wiki/Domain-specific_language
> 10. <a id="ref-10"></a> "Segmentation fault" in Wikipedia, 2026, https://en.wikipedia.org/wiki/Segmentation_fault


## Quick Start

Install from source using Cargo:

```shell
cargo install --path cli
```
> [!NOTE]
> Requires the `zstd` library to build the compiler. On Ubuntu: `sudo apt install libzstd-dev`.

For cli help reference:

```shell
plasm --help
```

For example, following command will parse `test.sm` file, analyse, stop on assembly stage and emit the result in a text format:

```shell
plasm emit asm test.sm
```

## Features Status Matrix

This is the roadmap for implementing a minimal working framework that will serve as the base for the proposed innovative features.

<table>
  <thead>
    <tr>
      <th>Feature</th>
      <th>Lexer</th>
      <th>AST</th>
      <th>HIR</th>
      <th>MIR</th>
      <th>LLVM-IR</th>
      <th>Example</th>
    </tr>
  </thead>
  <tbody>
    <tr>
      <th colspan="7" align="center">Variables & Functions</th>
    </tr>
    <tr>
      <th>Local variables</th>
      <td>✅</td>
      <td>✅</td>
      <td>✅</td>
      <td>✅</td>
      <td>✅</td>
      <td><code>let x = 1</code></td>
    </tr>
    <tr>
      <th>Function Definition</th>
      <td>✅</td>
      <td>✅</td>
      <td>✅</td>
      <td>✅</td>
      <td>✅</td>
      <td><code>fn func() {}</code></td>
    </tr>
    <tr>
      <th>Input Args</th>
      <td>✅</td>
      <td>✅</td>
      <td>✅</td>
      <td>✅</td>
      <td>✅</td>
      <td><code>fn func(arg: I32) {}</code></td>
    </tr>
    <tr>
      <th>Output Args</th>
      <td>✅</td>
      <td>✅</td>
      <td>✅</td>
      <td>✅</td>
      <td>✅</td>
      <td><code>fn func() -> I32 {}</code></td>
    </tr>
    <tr>
      <th>Function Calls</th>
      <td>✅</td>
      <td>✅</td>
      <td>✅</td>
      <td>✅</td>
      <td>✅</td>
      <td><code>func()</code></td>
    </tr>
    <tr>
      <th>Argument Passing</th>
      <td>✅</td>
      <td>✅</td>
      <td>✅</td>
      <td>✅</td>
      <td>✅</td>
      <td><code>func(var1, var2)</code></td>
    </tr>
    <tr>
      <th>Foreign Functions (C FFI)</th>
      <td>✅</td>
      <td>✅</td>
      <td>✅</td>
      <td>✅</td>
      <td>✅</td>
      <td><code>fn f(x: I32) -> I32</code></td>
    </tr>
    <tr>
      <th>Binary & Unary Operations</th>
      <td>✅</td>
      <td>✅</td>
      <td>⬜</td>
      <td>⬜</td>
      <td>⬜</td>
      <td><code>let y = x + 2</code></td>
    </tr>
    <tr>
      <th>Named Args</th>
      <td>✅</td>
      <td>⬜</td>
      <td>⬜</td>
      <td>⬜</td>
      <td>⬜</td>
      <td><code>func(arg2: var2, arg1: var1)</code></td>
    </tr>
    <tr>
      <th>Global Variables</th>
      <td>✅</td>
      <td>⬜</td>
      <td>⬜</td>
      <td>⬜</td>
      <td>⬜</td>
      <td><code>let SOME_CONSTANT: I32 = 42</code></td>
    </tr>
    <tr>
      <th>Module System</th>
      <td>⬜</td>
      <td>⬜</td>
      <td>⬜</td>
      <td>⬜</td>
      <td>⬜</td>
      <td><code>import some_module</code></td>
    </tr>
    <tr>
      <th>If</th>
      <td>⬜</td>
      <td>⬜</td>
      <td>⬜</td>
      <td>⬜</td>
      <td>⬜</td>
      <td><code>if cond {}</code></td>
    </tr>
    <tr>
      <th>While</th>
      <td>⬜</td>
      <td>⬜</td>
      <td>⬜</td>
      <td>⬜</td>
      <td>⬜</td>
      <td><code>while cond {}</code></td>
    </tr>
    <tr>
      <th>For loop (needs `iter`&`next` traits)</th>
      <td>⬜</td>
      <td>⬜</td>
      <td>⬜</td>
      <td>⬜</td>
      <td>⬜</td>
      <td><code>for val in iter {}</code></td>
    </tr>
    <tr>
      <th>Argument Defaults</th>
      <td>✅</td>
      <td>⬜</td>
      <td>⬜</td>
      <td>⬜</td>
      <td>⬜</td>
      <td><code>fn func(x: I32 = 0)</code></td>
    </tr>
    <tr>
      <th colspan="7" align="center">Typing System</th>
    </tr>
    <tr>
      <th>Primitive Types</th>
      <td>✅</td>
      <td>✅</td>
      <td>✅</td>
      <td>✅</td>
      <td>✅</td>
      <td><code>Bool, U8, I32, I1024, F64</code></td>
    </tr>
    <tr>
      <th>Tuples</th>
      <td>✅</td>
      <td>✅</td>
      <td>✅</td>
      <td>✅</td>
      <td>✅</td>
      <td><code>(I32, I32, I32)</code></td>
    </tr>
    <tr>
      <th>Arrays</th>
      <td>✅</td>
      <td>⬜</td>
      <td>⬜</td>
      <td>⬜</td>
      <td>⬜</td>
      <td><code>let a = [1, 2, 3]</code></td>
    </tr>
    <tr>
      <th>Structs</th>
      <td>✅</td>
      <td>✅</td>
      <td>✅</td>
      <td>✅</td>
      <td>✅</td>
      <td><code>struct {...}</code></td>
    </tr>
    <tr>
      <th>Struct Fields</th>
      <td>✅</td>
      <td>✅</td>
      <td>✅</td>
      <td>✅</td>
      <td>✅</td>
      <td><code>struct { field: I32 }</code></td>
    </tr>
    <tr>
      <th>Assignment</th>
      <td>✅</td>
      <td>✅</td>
      <td>✅</td>
      <td>✅</td>
      <td>✅</td>
      <td><code>a.b.c.d = 42</code></td>
    </tr>
    <tr>
      <th>Named Typing</th>
      <td>✅</td>
      <td>✅</td>
      <td>✅</td>
      <td>✅</td>
      <td>✅</td>
      <td><code>type MyType = struct {...}</code></td>
    </tr>
    <tr>
      <th>Reference Type</th>
      <td>⬜</td>
      <td>⬜</td>
      <td>⬜</td>
      <td>⬜</td>
      <td>⬜</td>
      <td><code>&x</code>/<code>Ref[T]</code></td>
    </tr>
    <tr>
      <th>Associated Functions</th>
      <td>✅</td>
      <td>✅</td>
      <td>✅</td>
      <td>✅</td>
      <td>✅</td>
      <td><code>fn MyType.my_method(self) -> I32 {...}</code></td>
    </tr>
    <tr>
      <th>Chained Calls</th>
      <td>✅</td>
      <td>✅</td>
      <td>✅</td>
      <td>✅</td>
      <td>✅</td>
      <td><code>Vec2.new(1, 2).len().to_string()</code></td>
    </tr>
    <tr>
      <th>String Literals</th>
      <td>⬜</td>
      <td>⬜</td>
      <td>⬜</td>
      <td>⬜</td>
      <td>⬜</td>
      <td><code>let a = "Hello world"</code></td>
    </tr>
    <tr>
      <th>Enums</th>
      <td>⬜</td>
      <td>⬜</td>
      <td>⬜</td>
      <td>⬜</td>
      <td>⬜</td>
      <td><code>type MyEnum = enum { A, B, C }</code></td>
    </tr>
    <tr>
      <th>Zero-Size Structs</th>
      <td>✅</td>
      <td>✅</td>
      <td>✅</td>
      <td>⬜</td>
      <td>⬜</td>
      <td><code>type None = struct {}</code></td>
    </tr>
    <tr>
      <th>Zero-Size Enums</th>
      <td>⬜</td>
      <td>⬜</td>
      <td>⬜</td>
      <td>⬜</td>
      <td>⬜</td>
      <td><code>type Never = enum {}</code></td>
    </tr>
    <tr>
      <th>Structs/Enums Composition</th>
      <td>✅</td>
      <td>✅</td>
      <td>✅</td>
      <td>⬜</td>
      <td>⬜</td>
      <td>See Examples Folder</td>
    </tr>
    <tr>
      <th>Unions</th>
      <td>⬜</td>
      <td>⬜</td>
      <td>⬜</td>
      <td>⬜</td>
      <td>⬜</td>
      <td><code>A | B | C</code></td>
    </tr>
    <tr>
      <th>Type Aliasing</th>
      <td>✅</td>
      <td>✅</td>
      <td>✅</td>
      <td>✅</td>
      <td>✅</td>
      <td><code>alias Pos = (I32, I32, I32)</code></td>
    </tr>
    <tr>
      <th>Phantom Generics</th>
      <td>⬜</td>
      <td>⬜</td>
      <td>⬜</td>
      <td>⬜</td>
      <td>⬜</td>
      <td><code>type List[phantom T] = struct { ptr: Ptr, len: UWord, cap: UWord }</code></td>
    </tr>
    <tr>
      <th>Casting</th>
      <td>⬜</td>
      <td>⬜</td>
      <td>⬜</td>
      <td>⬜</td>
      <td>⬜</td>
      <td><code>I32->Ptr</code> / <code>U32->MyId</code></td>
    </tr>
    <tr>
      <th colspan="7" align="center">Polymorphism</th>
    </tr>
    <tr>
      <th>Traits</th>
      <td>⬜</td>
      <td>⬜</td>
      <td>⬜</td>
      <td>⬜</td>
      <td>⬜</td>
      <td><code>trait fn default() -> Self</code></td>
    </tr>
    <tr>
      <th>Type Generics & Type Monomorphization</th>
      <td>✅</td>
      <td>✅</td>
      <td>⬜</td>
      <td>⬜</td>
      <td>⬜</td>
      <td><code>type Box[T] = struct { inner: T }</code></td>
    </tr>
    <tr>
      <th>Function Generics & Function Monomorphization</th>
      <td>⬜</td>
      <td>⬜</td>
      <td>⬜</td>
      <td>⬜</td>
      <td>⬜</td>
      <td><code>fn make_box[T](val: T) -> Box[T] {...}</code></td>
    </tr>
    <tr>
      <th>Implementations</th>
      <td>⬜</td>
      <td>⬜</td>
      <td>⬜</td>
      <td>⬜</td>
      <td>⬜</td>
      <td><code>impl fn Vec2.add(l, r: Vec2) -> Vec2 {...}</code></td>
    </tr>
    <tr>
      <th>Blanket implementations</th>
      <td>⬜</td>
      <td>⬜</td>
      <td>⬜</td>
      <td>⬜</td>
      <td>⬜</td>
      <td><code>impl fn [T].debug() {...}</code></td>
    </tr>
    <tr>
      <th><code>with</code> Bound</th>
      <td>⬜</td>
      <td>⬜</td>
      <td>⬜</td>
      <td>⬜</td>
      <td>⬜</td>
      <td><code>trait fn iter[I](Self) -> I with I.next</code> / <code>trait fn next(iter: Self) -> type Item | None</code></td>
    </tr>
    <tr>
      <th>Associated Types</th>
      <td>⬜</td>
      <td>⬜</td>
      <td>⬜</td>
      <td>⬜</td>
      <td>⬜</td>
      <td><code>trait fn add[R](Self, R) -> type Output</code></td>
    </tr>
    <tr>
      <th>Dynamic Dispatch / Type Erasure</th>
      <td>⬜</td>
      <td>⬜</td>
      <td>⬜</td>
      <td>⬜</td>
      <td>⬜</td>
      <td><code>fn sum_len[any T](list: List[T]) -> UWord with T.len {...}</code></td>
    </tr>
    <tr>
      <th>Closure</th>
      <td>⬜</td>
      <td>⬜</td>
      <td>⬜</td>
      <td>⬜</td>
      <td>⬜</td>
      <td><code>fn(x) x + 1</code></td>
    </tr>
    <tr>
      <th colspan="7" align="center">Metaprogramming & Compile-time</th>
    </tr>
    <tr>
      <th>Compile-Time Reflection / AST Representation Access</th>
      <td>⬜</td>
      <td>⬜</td>
      <td>⬜</td>
      <td>⬜</td>
      <td>⬜</td>
      <td><code>SomeStruct.ast.fields[0].name</code></td>
    </tr>
    <tr>
      <th>Meta Functions</th>
      <td>⬜</td>
      <td>⬜</td>
      <td>⬜</td>
      <td>⬜</td>
      <td>⬜</td>
      <td><code>meta fn add_defaults(func: ast.Function) -> ast.Function {...}</code></td>
    </tr>
    <tr>
      <th>Compile-Time Evaluation</th>
      <td>⬜</td>
      <td>⬜</td>
      <td>⬜</td>
      <td>⬜</td>
      <td>⬜</td>
      <td><code>let value = @retrieve_value_from_db(...)</code></td>
    </tr>
    <tr>
      <th colspan="7" align="center">Algebraic Effects</th>
    </tr>
    <tr>
      <th>Effect Definition</th>
      <td>⬜</td>
      <td>⬜</td>
      <td>⬜</td>
      <td>⬜</td>
      <td>⬜</td>
      <td><code>effect async { fn await() {...} }</code></td>
    </tr>
    <tr>
      <th>Effect Usage</th>
      <td>⬜</td>
      <td>⬜</td>
      <td>⬜</td>
      <td>⬜</td>
      <td>⬜</td>
      <td><code>async fn async_fn() { return await async_fn_2() }</code></td>
    </tr>
    <tr>
      <th>Effect Generics</th>
      <td>⬜</td>
      <td>⬜</td>
      <td>⬜</td>
      <td>⬜</td>
      <td>⬜</td>
      <td>WIP</td>
    </tr>
    <tr>
      <th>Effect Polymorphism</th>
      <td>⬜</td>
      <td>⬜</td>
      <td>⬜</td>
      <td>⬜</td>
      <td>⬜</td>
      <td><code>fn map[I, F, O](iterator: I, func: F) -> O with next[I, O]</code></td>
    </tr>
    </tr>
    <tr>
      <th>Effect Sets</th>
      <td>⬜</td>
      <td>⬜</td>
      <td>⬜</td>
      <td>⬜</td>
      <td>⬜</td>
      <td><code>effect syscall { read, write, open, close, ... }</code></td>
    </tr>
    <tr>
      <th colspan="7" align="center">Memory Regions</th>
    </tr>
    <tr>
      <th>Reference Capabilities</th>
      <td>⬜</td>
      <td>⬜</td>
      <td>⬜</td>
      <td>⬜</td>
      <td>⬜</td>
      <td><code>&raw x, &const x, &mut x, &view x, &own x, &peek x, &tag x</code></td>
    </tr>
    <tr>
      <th colspan="7" align="center">Standard Library</th>
    </tr>
    <tr>
      <th>Binary & Unary Operation Traits</th>
      <td>⬜</td>
      <td>⬜</td>
      <td>⬜</td>
      <td>⬜</td>
      <td>⬜</td>
      <td><code>add, mul, neg, and</code></td>
    </tr>
    <tr>
      <th>Strings</th>
      <td>⬜</td>
      <td>⬜</td>
      <td>⬜</td>
      <td>⬜</td>
      <td>⬜</td>
      <td><code>CString, UTF8String, UTF32String</code></td>
    </tr>
    <tr>
      <th>Vector/List</th>
      <td>⬜</td>
      <td>⬜</td>
      <td>⬜</td>
      <td>⬜</td>
      <td>⬜</td>
      <td><code>List[T]</code></td>
    </tr>
    <tr>
      <th>HashMap</th>
      <td>⬜</td>
      <td>⬜</td>
      <td>⬜</td>
      <td>⬜</td>
      <td>⬜</td>
      <td><code>HashMap[K, V]</code></td>
    </tr>
    <tr>
      <th>Int (bit unlimited, heap allocated)</th>
      <td>⬜</td>
      <td>⬜</td>
      <td>⬜</td>
      <td>⬜</td>
      <td>⬜</td>
      <td><code>let v: Int = 9999999999999</code></td>
    </tr>
    <tr>
      <th>Decimal</th>
      <td>⬜</td>
      <td>⬜</td>
      <td>⬜</td>
      <td>⬜</td>
      <td>⬜</td>
      <td><code>let v: Decimal = 0.1 + 0.2</code></td>
    </tr>
    <tr>
      <th>Iter Traits</th>
      <td>⬜</td>
      <td>⬜</td>
      <td>⬜</td>
      <td>⬜</td>
      <td>⬜</td>
      <td><code>trait fn iter[I](Self) -> I with I.next</code> <code>trait fn next(iter: Self) -> type Item | None</code></td>
    </tr>
  </tbody>
</table>

For more information visit [the specification repo](https://github.com/plasm-lang/spec).

## Contributing

Plasm is currently in an active phase of core development, and open-source contributions are highly encouraged. Whether you are interested in implementing a specific feature from the roadmap, refining intermediate representations, or optimizing the compilation pipeline, your participation is welcome.

There is no strict contribution flow at this stage. If you would like to take on a task, propose an architectural improvement, or simply participate in the development process, please join our community server and let us know what you want to work on.

[![Discord](https://img.shields.io/badge/Discord-Server-5865F2?style=for-the-badge&logo=discord&logoColor=white)](https://discord.gg/FwBDKTAjnw)

## The Compilation Flow

```
                                 HIR                               Codegen (LLVM)
                           ________________             _____________________________________
                          |                |           |                                     |
 code -> tokens -> AST -> | OptHIR -> THIR | -> MIR -> | LLVM-IR -> ASM -----> artifacts ----|--> linker -> Exe
   |        |       |     |_____________|__|     |     |    |        |     (.o/.a/.bc/.wasm) |
   |        |----> CST                  |        |     |____|________|_______________________|
   |                |                   |        |          |        |
   |                |                   |        |          |        |
Visible         Visible              Visible  Visible    Visible  Visible
in IDE          in IDE               in IDE   in IDE     in IDE   in IDE


AST         Abstract Syntax Tree
CST         Concrete Syntax Tree
IR          Intermediate Representation
HIR         High-level IR
OptHIR      Optionally typed HIR
THIR        Typed HIR
MIR         Middle-level IR
Codegen     Code Generation
LLVM        An external compiler backend
ASM         Assembly code
Exe         Executable file
CLI         Command Line Interface
```

## Sub-Modules Description

- `ast/` - Abstract Syntax Tree + Parser
- `cli/` - Command Line Interface wrapper
- `codegen/` - LLVM IR + translator from MIR to LLVM IR + artifacts generation utilities
- `diagnostic/` - Utilities to track errors during compilation process like `Span`, code snippets, and errors container
- `examples/` - Plasm language examples
- `hir/` - High-level IR, OptHIR, THIR + translator from AST + types annotator
- `mir/` - Middle-level IR + translator from HIR
- `orchestrator/` - Compilation flow management utilities (Parallel compilation, linkers controller, configuration reader)
- `tokenizer/` - Tokens description + lexer + from bytes to tokens stream
- `utils/` - Common utilities shared across most modules (e.g., shared data types)

---

Under [Apache License 2.0](https://github.com/plasm-lang/plasm/blob/main/LICENSE) — forever free to use for any purpose.
