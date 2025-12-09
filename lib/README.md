# CakeML OCaml Compiler Library Structure

This directory contains the OCaml implementation of the CakeML compiler backend, translated from HOL4 logical definitions.

## Directory Organization

```
lib/
├── common/         # Shared types and utilities
├── ast/            # Source language AST
├── ir/             # Intermediate representations
├── transform/      # Required IR-to-IR transformations
├── optimize/       # Optional optimization passes
├── backend/        # Code generation (future)
└── target/         # Architecture-specific backends (future)
```

### Why this structure?

The HOL4 source has a flat directory structure (`compiler/backend/` with ~198 files). The OCaml implementation uses a hierarchical structure for better organization:

**Benefits:**
- **Discoverability**: Related files are grouped together
- **Dependencies**: Clear separation of concerns
- **Maintainability**: Easier to navigate and understand
- **Modularity**: Can build/test components independently

### transform/ vs optimize/

This distinction is NOT present in HOL4 but is a common compiler design pattern:

| Directory | Purpose | Required? | Examples |
|-----------|---------|-----------|----------|
| `transform/` | IR-to-IR transformations | ✅ Required | source_to_flat, flat_to_clos, bvl_to_bvi |
| `optimize/` | Within-IR optimizations | ⚠️ Optional | bvi_let, bvl_inline, bvi_tailrec |

**Key difference:**
- **Transformations** change the IR language (input ≠ output)
- **Optimizations** preserve the IR language (input = output type)

This separation allows:
- Disabling optimizations for debugging
- Testing base compiler without optimizations
- Clear identification of critical vs optional passes

## Module Descriptions

### common/
**File:** `common.ml`

Contains shared types used throughout the compiler:
- Operation types: `lit`, `opn`, `opb`, `opw`, etc.
- Configuration: `word_size`, `shift`, `fp_*`
- Data structures: `num_set`, `num_map`
- Runtime constants: tag values, stub locations

**Design Note:** AST operation types are here (not in ast/) to avoid circular dependencies. See `common.ml` header for detailed explanation.

### ast/
**File:** `ast.ml`

The CakeML source language AST, representing programs before any compilation:
- Name types: `var_n`, `con_n`, `mod_n`, `type_n`, `tvar_n`
- Expression types: `exp`, `pat`, `dec`
- Type system: `t` (types), type classes
- Top-level: `top`, `prog`

**Corresponds to:** `semantics/astScript.sml` in HOL4

### ir/
Intermediate representation languages, each representing a stage of compilation:

| File | IR Name | Description | HOL4 Source |
|------|---------|-------------|-------------|
| `flatLang.ml` | flatLang | After module resolution | `flatLangScript.sml` |
| `closLang.ml` | closLang | Closure language | `closLangScript.sml` |
| `bvl.ml` | BVL | Bytecode Value Language | `bvlScript.sml` |
| `bvi.ml` | BVI | Bytecode Value Intermediate | `bviScript.sml` |
| `dataLang.ml` | dataLang | First imperative IR | `dataLangScript.sml` |

**Design:** Each IR is progressively lower-level, removing abstractions:
- flatLang: Remove modules, resolve names
- closLang: Explicit closures
- BVL: No closures (converted to data)
- BVI: Bytecode with optimizations
- dataLang: Imperative operations

### transform/
Required IR-to-IR transformation passes:

| File | Transformation | Input → Output | Complexity |
|------|----------------|----------------|------------|
| `source_to_flat.ml` | Module resolution | Ast.prog → FlatLang.dec | MEDIUM |
| `flat_to_clos.ml` | Closure conversion prep | FlatLang → ClosLang | MEDIUM |
| `clos_to_bvl.ml` | Remove closures | ClosLang → BVL | HIGH |
| `bvl_to_bvi.ml` | Lower to bytecode | BVL → BVI | MEDIUM |

**Note:** Each transformation is essential for compilation. Disabling any will break the pipeline.

### optimize/
Optional optimization passes within the same IR:

| File | Optimization | IR | Description | Status |
|------|--------------|-------|-------------|--------|
| `bvi_let.ml` | Let propagation | BVI → BVI | Remove/simplify Let bindings | ✅ Complete |
| `bvl_inline.ml` | Function inlining | BVL → BVL | Inline small functions | ✅ Complete |
| `bvi_tailrec.ml` | Tail recursion | BVI → BVI | Optimize tail calls | ⚠️ Stub only |

**Design:** These can be disabled for debugging or reduced compilation time.

## Dependency Graph

```
common
  ↓
ast ← (depends on common)
  ↓
ir ← (depends on common, ast)
  ↓
transform ← (depends on common, ast, ir)
  ↓
optimize ← (depends on common, ir, transform)
```

**Key invariant:** No circular dependencies. Each layer only depends on layers above it.

## Build System

Using **dune** with per-directory `dune` files:

```dune
(library
 (name common)
 (public_name cakeml.common)
 (wrapped false)
 (libraries str))
```

- `wrapped false`: Allows `open Common` instead of `Common.Common`
- `libraries`: External dependencies (str for IntSet/IntMap)
- `public_name`: Can be used as `cakeml.common` in other projects

## Testing

Tests are in `../test/` directory:
- Each module has a corresponding test file (e.g., `test_bvl_inline.ml`)
- Run all tests: `dune runtest`
- Run specific test: `dune exec test/test_bvl_inline.exe`

**Current status:** 197 tests, 100% passing

## Translation Guidelines

When translating from HOL4 to OCaml:

1. **Types:** `Datatype: ... End` → `type ... = ...`
2. **Functions:** `Definition ... End` → `let rec ... = ...`
3. **Skip:** All `Theorem`, `Proof`, `QED` blocks
4. **Modules:** Group related definitions into appropriate directory
5. **Dependencies:** Add to `(libraries ...)` in dune file

## Future Work

Planned directories (not yet implemented):

- **backend/**: Register allocation, GC implementation, pattern match compiler
- **target/**: Architecture-specific code generation (x64, ARM8, RISC-V, etc.)

See `SYSTEMATIC_COMPLETION_PLAN.md` for detailed roadmap.

## References

- **HOL4 Source:** `../compiler/backend/` (relative to ocaml-cakeml/)
- **HOL4 Semantics:** `../semantics/` (AST definitions, formal semantics)
- **Plan:** `../SYSTEMATIC_COMPLETION_PLAN.md` (translation progress)
- **Review:** `../ARCHITECTURAL_REVIEW.md` (design analysis)
