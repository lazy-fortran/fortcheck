# Plan of fortcheck

## Design

- **Input** is the tree, names and types of FortFront. The rules of fortcheck never read source text. Contracts are part of the grammar and stand in the tree.
- **Every place with a risk gets one of three answers:** proven, not proven, marked `unsafe` with a reason. Nothing is passed over in silence, also not a procedure that
  the analysis cannot follow.
- **One procedure at a time.** Its contract and effects form a summary in the module interface. A change is checked again in this procedure and in callers whose
  summaries changed.
- **Output:** messages in the common form, and a file of proven places. ffc leaves out the run-time checks there. The file carries the hash of the source and of all
  module interfaces used.
- **The solver z3 is optional.** Without it fewer places are proven, and no answer becomes wrong.
- Written in Core, one procedure per rule, each with one valid and one invalid program.

## Steps

0. [x] Files in the order of their modules, included files, preprocessor, all mistakes of the language in one run. Open: all branches of the preprocessor ([#52](https://github.com/lazy-fortran/fortcheck/issues/52)).
1. [x] Values before use, allocation, pointers, optional arguments and indices, on the new tree. Reported is what is wrong each time it is reached. An index that is only
       wrong for some values, such as `t(n)` when `n` can be 0, belongs to step 4. The old analysis reported it always.
       Components and pointers in them are followed across calls (`src/component_values.f90`), but not in procedures with `goto`, nor through extended types.
2. [x] Ignored status (`src/ignored_status.f90`), unreachable code (`src/unreachable.f90`), aliasing of arguments and module variables from the effects of all
       procedures (`src/effects.f90`), also those of other modules. Open: an argument of the caller that is passed twice ([#49](https://github.com/lazy-fortran/fortcheck/issues/49)).
3. [x] Contracts: `require`, `ensure`, `invariant`, `assume`, `must_use` (`src/contract_terms.f90`). Reported is what is broken each time.
4. [ ] Report of every place that is not proven (`--strict`, first part done). Open: values that results and `intent(out)` arguments have to get ([#46](https://github.com/lazy-fortran/fortcheck/issues/46)), values of
       single array elements ([#50](https://github.com/lazy-fortran/fortcheck/issues/50)), conditions on module
       variables that hold between procedures. In F1 423 bounds of indices are not proven, in the kernel of FortOS 987, most of them because of module variables. Level *strict* for the kernel of FortOS and the compiler F1. Neither uses pointers.
5. [ ] File of proven places, run-time checks in ffc for the others. Integer overflow is reported if it happens each time, with `--strict` also
       if it is not proven impossible. Open: 64-bit integers ([#51](https://github.com/lazy-fortran/fortcheck/issues/51)), division by zero ([#47](https://github.com/lazy-fortran/fortcheck/issues/47)), quotients such as `1/2` in
       real expressions ([#48](https://github.com/lazy-fortran/fortcheck/issues/48)).
6. [ ] Data races in OpenMP (`src/parallel_regions.f90`, `src/data_races.f90`): a write by all threads is reported, and an element
       that two iterations use, also in `do concurrent` (`src/iterations.f90`). Open: `target`, fixed form, report of what is not proven. The lifetime of pointers (`lose_memory` and
       `check_targets` in `src/value_flow.f90`) is followed for whole variables in one procedure. Open: components, effects of calls.
7. [ ] Rules taken from fluff: loop order (`src/loop_order.f90`), missing `implicit none` and `intent` (`src/missing_declarations.f90`).
       gfortran finds unused variables and temporary arrays. Open: allocation in loops, all cases of a `select case` over named
       constants handled.
8. [ ] Contracts on types, contents of arrays and earlier values. Ranges and units of numbers. Each only when a program of ours needs it.

## Measures

- At least 200 small programs with one planted error each: strict mode reports every one, or the run-time check stops it.
- Random programs that pass strict mode are never stopped by the checks of gfortran.
- Rules that run without being asked have practically no false alarms, measured on our own repositories.
- Time: a changed file is checked faster than gfortran compiles it.

No comparison with Rust is published before the first two hold.
