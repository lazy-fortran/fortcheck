# fortcheck

Finds errors in Fortran programs before they run: memory, indices, aliasing, data races, ignored errors, broken contracts. It is a library in Fortran on
[FortFront](https://github.com/lazy-fortran/fortfront), works with every compiler, and is used through [fo](https://github.com/lazy-fortran/fo) as `fo lint` and `fo check`.

**State:** planned. `fo lint` runs the first version of the analysis today, from the old FortFront
([description](https://github.com/lazy-fortran/fortfront/blob/old-compiler/docs/architecture/SAFETY_ANALYSIS.md)). It is written again here.

```fortran
subroutine solve(m, lda, a)
  !$fo require(lda >= max(1, m))
```

[Safe Fortran](https://github.com/lazy-fortran/standard/blob/main/docs/safe-fortran.md) defines rules, levels and contracts, [PLAN.md](PLAN.md) the order of work and the
[design of the toolchain](https://github.com/lazy-fortran/.github/blob/main/TOOLCHAIN.md) the borders to the other projects.

MIT license.
