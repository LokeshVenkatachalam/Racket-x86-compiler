# Assignment 3

## Exercise 3.2 Implement the uncover_live pass.

Store the sequence of live-after sets in the info field of the Block structure.
We recommend creating an auxiliary function that takes a list of instructions and an initial live-after set (typically empty) and returns the list of live-after sets.
We recommend creating auxiliary functions to

1. compute the set of locations that appear in an arg,
2. compute the locations read by an instruction (the `R` function)
3. the locations written by an instruction (the `W` function).

The `callq` instruction should include all the caller-saved registers in its write set `W` because the calling convention says that those registers may be written to during the function call.
Likewise, the `callq` instruction should include the appropriate argument-passing registers in its read set `R`, depending on the arity of the function being called. (This is why the abstract syntax for callq includes the arity.)

## Exercise 3.3 Implement the compiler pass named build_interference

Implement the compiler pass named build_interference according to the algorithm suggested here.
We recommend using the Racket graph package to create and inspect the interference graph.
The output graph of this pass should be stored in the info field of the program, under the key conflicts

## Exercise 3.4 Implement the allocate_registers pass

Implement the allocate_registers pass.
Create five programs that exercise all aspects of the register allocation algorithm, including spilling variables to the stack.
Replace `assign_homes` in the list of passes in the run-tests.rkt
script with the three new passes: `uncover_live`, `build_interference`, and
`allocate_registers`.
Temporarily remove the call to `compiler-tests`.
Run the script to test the register allocator.

## Exercise 3.5 Update the patch_instructions compiler pass

Update the patch_instructions compiler pass to delete trivial moves.
Run the script to test the patch_instructions pass.

## Exercise 3.6 Update the prelude_and_conclusion pass as described in this

Update the prelude*and_conclusion pass as described in this section.
In the `run-tests.rkt` script, add `prelude_and_conclusion` to the list of passes and the call to `compiler-tests`.
Run the script to test the complete compiler for $L*{Var}$ that performs register allocation.
