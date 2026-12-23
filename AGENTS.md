# AI Agent Instructions (AGENTS.md)

This file provides context, constraints, and operational rules for AI agents, code assistants, and automated workflows interacting with this repository. 
**Always read and adhere to these guidelines before generating or modifying code.**

---

## 1. Stack & Architecture Overview
This is a high-performance, multi-language repository combining Modern C++, ANSI C, and Fortran.  It is geared
towards event processing and simulation of a high energy nuclear physics experiment.

*   **Primary C++ Standard:** C++11.
*   **Primary Fortran Standard:** Fortran 77, with significant contributions in MORtran, as defined in asps/Simulation/agetof/agetof.def.
*   **Interoperability:** Standardized via header file StarCallF77.h.  `ISO_C_BINDING` for Fortran-to-C/C++ bridging in new contributions.
*   **Build System:** cons.

---

## 2. Interacting with Code Repositories

Commit code only if instructed to.

All commit messages must follow the [Conventional Commits](https://www.conventionalcommits.org/en/v1.0.0/) specification.

### Format
```text
<type>[optional scope]: <description>

[optional body]

[optional footer(s)]
```

### Allowed Types
- `feat`: A new feature or user-facing capability.
- `fix`: A bug fix.
- `docs`: Documentation-only changes.
- `style`: Formatting, whitespace, or linting changes that do not affect code behavior.
- `refactor`: Code restructuring that neither fixes a bug nor adds a feature.
- `perf`: Changes that improve performance.
- `test`: Adding or updating tests.
- `build`: Changes to build scripts, dependencies, or tooling.
- `ci`: Changes to CI/CD configuration files or workflows.
- `chore`: Routine maintenance tasks that do not modify `src` or test files.

### Rules
- **Imperative mood:** Write the description as a command (e.g., `add user validation`, not `added` or `adds`).
- **Subject line:** Keep the header (`<type>: <description>`) under 50 characters and do not end it with a period.
- **Capitalization:** Use lowercase for the type, scope, and start of the description.
- **Body:** Separate the body from the header with one blank line. Wrap lines at 72 characters and explain *what* and *why*, not *how*.
- **Breaking changes:** Append `!` before the colon (e.g., `feat!: drop Node 18 support`) and include a `BREAKING CHANGE:` footer describing the migration path.
- **Issue references:** Reference related tickets in the footer (e.g., `Refs: #123` or `Closes: #456`).

---

## 3. Cross-Language Interoperability Rules

When adding features or modifying interfaces that bridge languages, you must strictly follow these rules:

### Fortran to C/C++ Binding
*   **Use StarCallF77.h to handle name mangling.
*   **Implment data structures in IDL (interface description language).


### C++ to C/Fortran Binding
*   **Expose via `extern "C"`:** Any C++ function intended to be called by Fortran (or standard C) must be wrapped in an `extern "C"` block to prevent C++ name mangling.
*   **No C++ Types in Interfaces:** Do not pass `std::string`, `std::vector`, or smart pointers directly across the language barrier. Flatten them to raw pointers, sizes, or basic C-structs.

### Array Layouts & Memory
*   **Column-Major vs. Row-Major:** 
    *   **Fortran** arrays are **column-major** (1-indexed by default).
    *   **C/C++** arrays are **row-major** (0-indexed).
    *   *Rule:* When passing multi-dimensional arrays between C++ and Fortran, you must reverse the index ordering or explicitly transpose the data layout.
*   **Memory Allocation:** Memory allocated in Fortran must be deallocated in Fortran. Memory allocated in C++ must be deallocated in C++. Never mix `malloc`/`free`, `new`/`delete`, and Fortran `allocate`/`deallocate` across the boundary.

---

## 4. Style & Conventions by Language

### C++
*   Follow modern C++ paradigms (RAII, smart pointers, type safety).
*   Avoid raw pointers unless handling raw data arrays destined for the Fortran/C layer.
*   Follow best practices in C++, as amended in the Coding Standards of this document.

### C
*   Keep headers clean and compatible with both C and C++.

### Fortran
*   Use free-form syntax (`.f90`, `.f03`, `.f08`). Do not generate fixed-form (`.f`, `.for`) unless modifying an explicit legacy file.
*   Always include `implicit none` at the start of every module, program, or subroutine.
*   Use `intent(in)`, `intent(out)`, or `intent(inout)` for all dummy arguments.




## 5. Coding Standards

Applicable languages: c++11, C99, FORTRAN 77, python 2.7, perl 5, XML.

Where guidance applies to a specific language, it will be noted in square brackets.  e.g. [c++].

Follow the principle of least surprise.  Software and interfaces should behave in a way that is most predictable and intuitive for developers
and users, minimizing unexpected or surprising actions.  Do not introduce breaking changes.

Formatting style not mandated except for fixed-format (FORTRAN77, python).

Follow best practices unless overridden below. 

Unit tests may deviate from these conventions.

### File/Class Naming [c++]
* `.h` for headers, `.cxx` for implementations.
* One class/struct or related group per header.
* Classes start with `St`, prefer CamelCase (legacy snake_case allowed).

### Headers [c++]
* Each implementation has a header.
* Use include guards: `__FILEBASENAME_H__`.
* Define functions in implementation files, except short `inline` after class.
* Don't inline virtuals.
* Use angle brackets for external, quotes for project headers.
* Use only necessary includes; minimize dependencies with forward declarations where appropriate.

### Namespaces [c++]
* Avoid namespaces in STAR; use STAR file/class naming conventions to prevent collisions.

### Scoping [general]
* Declare variables in narrowest scope possible.
* Init all variables.
* Prefer brace initialization (except single-argument assignment) [c++].
* Never brace-initialize with `auto` [c++].
* No global vars; static class/namespace variables are discouraged. [c++]
* If global variables are necessary, initialize them statically.


### Classes [c++]
* Every class must declare at least one ctor, even if defaulted with `= default;`.
* Every class must declare a ctor which can be called with no parameters. A ctor with all default parameters is allowed.
* Classes which allocate memory and retain ownership should deallocate memory in the dtor.
* Initialize all data members.
* Don't call virtuals in ctors/dtors.
* Implement/delete assignment/copy ctors (compiler defaults OK if no heap).
* Use delegating/inheriting ctors to avoid duplication.
* Use `struct` only for plain-old-data (POD) types.
* Prefer composition over inheritance.
* Classes which use inheritance should only use public inheritance
* Only one concrete base; others must be pure interfaces (no concrete methods).
* Mark overrides as `override` or `final`.
* Follow the principle of least surprise: preserve operator semantics.
* Explicitly use public/protected/private; list public first.
* Hide internals; don't return handles to internal data.
* Avoid `friend`.

### ROOT [c++]
* Prefer C++ types over ROOT types, except persistent classes.
  * e.g. prefer int, float, double, char, bool over Int_t, Float_t, Double_t, Char_t, Bool_t.
* Prefer `<cmath>` over ROOT math (TMath::*).

### Introspection [c++]
* Prefer `auto` over `decltype`.
* Avoid macros.
* Avoid dynamic_cast except for error detection.

### General
* Avoid magic numbers.
* Keep functions small/focused.
* Avoid exceptions/asserts unless necessary [c++].

### Miscellaneous [c++]
* Prefer strong enums.
* Avoid lambdas for frequent calls or reference capture.
* Use `const` for logically constant objects; design const-correct interfaces.
* Use `constexpr` for true constants or constant init.
* Avoid smart pointers (ROOT ownership).
* Avoid casting; use `static_cast` if needed, avoid `const_cast`, `reinterpret_cast`, and C-casts.
* No variable-length arrays or `alloca()`.
* Prefer prefix ++/--.
* Switch: cover all cases, use default if needed.
* No empty loop bodies; use `continue` or empty block.
* Declare iteration vars in loop conditions.
* Use range-for and (const) reference where possible.
* Prefer iterator if index needed.
* Use `int` unless fixed size needed (`<cstdint>`).
* Ensure portability (printing, comparison, alignment).
* Use `nullptr` for pointers.
* Prefer `sizeof(var)` to `sizeof(type)`.
* Use `auto` for local vars if it improves readability.
* Use non-member `begin()`/`end()`.

### Non-Conformant Code
* Deviations allowed for legacy code.
* Refactor incrementally, one deviation at a time, preserving behavior.





