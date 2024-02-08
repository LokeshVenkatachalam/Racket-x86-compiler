# Exercise 2.3:

Implement the `remove_complex_operands` function in `compiler.rkt`.

Create three new `LVar` programs that exercise the interesting code in the `remove_complex_operands` pass.

Follow the guidelines regarding file names described in exercise 2.2. In the `run-tests.rkt` script, add the following entry to the list of passes, and then run the script to test your compiler.

```racket
(list "remove-complex" remove_complex_operands interp_Lvar type-check-Lvar)
```

In debugging your compiler, it is often useful to see the intermediate programs that are output from each pass.

To print the intermediate programs, place `(debug-level 1)` before the call to `interp-tests` in `run-tests.rkt`.
