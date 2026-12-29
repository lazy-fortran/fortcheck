# fortcheck

Finds errors in Fortran programs before they run: memory, indices, aliasing, data races, ignored errors, broken contracts. It is a library in Fortran on
[FortFront](https://github.com/lazy-fortran/fortfront), works with every compiler, and is used through [fo](https://github.com/lazy-fortran/fo) as `fo lint` and `fo check`.

**State:** the rules of the language are checked, for files that belong together and with all mistakes in one run. In a program without such mistakes, variables without a
value and memory, pointers and optional arguments that are not there are found, if the use is wrong on every way that leads to it. Indices are found that are outside the
bounds each time they are reached, or in the first or last round of a loop. Imported names that nothing needs are reported as advice, and so are conditions such as
`i <= n .and. a(i) > 0`, because Fortran may read `a(i)` first.
Also reported is a variable that a call passes twice, or that the procedure uses directly too, if the procedure changes it: `call push(stack(1))` passes an element, and
`push` moves `stack` to larger memory before it reads the element.
A component without a value is found across calls: `call standardise(a)` is reported if `standardise` reads `a%sign` in every call and nothing before has set it, for
example because `classify` has to run first. So are variables that an `intent(out)` argument leaves without a value, pointers whose state is asked for before they have
one, groups of `namelist` that are written with a variable without a value, variables of modules that are read and set nowhere, and an external procedure with the name of a module.
A status that nobody looks at is reported too: the variable of `stat=` or `iostat=`, or an argument such as `ierr` or `status`, if nothing reads it before it is lost
or another status takes its place. A variable whose name begins with `ignored` says that this is meant. Statements behind a `return`, a `stop` or an endless loop are
reported as unreachable.
An integer beyond the range of its kind is reported if it is so each time, or in the first or last round of a loop. 64-bit integers are not checked.
A pointer is reported that is used after its memory was given back with another pointer, with the variable itself or at the end of a `block`, and one that a caller can
still see when the variable it points to ends with the procedure.
Memory leaks are reported: a pointer of a procedure is the only way to memory from `allocate`, and it ends or gets other memory before a `deallocate`. A pointer that
the program passes on, such as `head => new`, is left out, and so are pointers in components.
Loops are reported that can change places and go through memory in steps, such as `a(i, j)` with `j` inside, modules and programs without `implicit none`, and
arguments without `intent` of procedures in modules.
Programs in a folder `test` or `tests` are reported that end without an error whatever happens. Advice about generated files is left out.
`fo lint` uses the same library and says the same.

Data races of OpenMP are reported: a shared variable that every thread of a parallel region or loop writes, directly or in a procedure that it calls, without
`atomic`, `critical`, `single`, `reduction` or a lock. An element counts as shared if its index does not depend on the divided loop. A write under a condition on
the loop variable or on the variable itself, such as `if (i == 1)`, is not reported. A variable is reported that a thread sets
in one `critical` section and reads back in a later one of the same name, because another thread can set it in between. In these loops
and in `do concurrent`, an element is reported that one iteration writes and another one uses, such as `a(i) = a(i - 1)`. Fixed form and `target` are open.

```
$ fortcheck p.f90 m.f90
p.f90:8:17: error: not declared: missing
  8 |   r = area(a) + missing
    |                 ^
m.f90:11:15: error: no component of this type: z
  11 |     r = p%x*p%z
     |               ^
$ fortcheck q.f90
q.f90:12:9: error: not allocated here: work
  12 |         work(1) = 0
     |         ^
$ fortcheck s.f90
s.f90:13:7: error: above the upper bound in the last round of a loop: i
  13 |     a(i + 1) = a(i)
     |       ^
```

The order of the files does not matter. `-I FOLDER` names folders of included files, `-D MACRO` macros for the preprocessor, `--language 2018` one of the
[languages of FortFront](https://github.com/lazy-fortran/fortfront#readme). Without it, what gfortran accepts is right. Names from a module that is in none of the files are not checked, and the output names the module.
1,097 files with 427,000 lines take 1.8 s.

A program calls `check_files` of the module `fortcheck`. The front end ends at the first mistake, so `check_files` starts the program itself again with the arguments that
`run_worker` of `fortcheck_worker` takes, each time without the statement at fault.

Contracts are comments on lines of their own:

```fortran
subroutine take(from, first, part)
  !$fo require(first > 0 .and. size(from) >= first)   every call has to fulfil it, the procedure can rely on it
  !$fo ensure(allocated(part))                        holds at every return, the caller can rely on it
  !$fo must_use(left)                                 the caller has to look at this argument
```

`!$fo invariant(...)` holds in every round of a loop, `!$fo assume(...)` is believed without a check. Reported is a call, a return or a round that breaks the condition on
every way that leads to it.

With `--strict`, every place is reported that is not proven to be right: indices, substrings, sums and products of integers, memory, contracts, values that are given on some ways only, and
procedures with `goto` or `entry`. Two parts of one array in a call are reported too if they are not proven to be apart, such as
`x(1:5)` and `x(k:k + 4)`, and one of them changes. So is a `select case` without `case default` if
its cases are constants of one declaration or `enum` and one of these is missing. Pointers, parallel regions and calls to C are reported too, unless the file has a line such as
`!$fo unsafe(pointer): the list is freed in close_list`. The other kinds are `omp`, `ffi`, `size` for text and array arguments with a size of their own, and `interface` for procedures without an interface. A place counts as right behind its first report, so each cause appears once. Not covered yet are elements of an array without a
value, values that other procedures have to give, 64-bit integers that leave their range, and pointers whose memory is perhaps gone. So a program without a report is not proven to be safe.

[Safe Fortran](https://github.com/lazy-fortran/standard/blob/main/docs/safe-fortran.md) defines rules, levels and contracts, [PLAN.md](PLAN.md) the order of work and the
[design of the toolchain](https://github.com/lazy-fortran/.github/blob/main/TOOLCHAIN.md) the borders to the other projects.

MIT license.
