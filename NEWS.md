# r2tinycc 0.1.1

* Show how to combine vector calculations, extract fields from records and
  reduce temporary allocations alongside numerical loop examples.
* Simplify all six tutorials, the five example scripts and the R help pages.
  Explain when to keep the original R function and how to check what ran.
* Make the offline handbook easier to navigate on small screens.

The public API and compiler behavior are unchanged.

# r2tinycc 0.1.0

* Translate functions and scripts into C and compile them in memory with Rtinycc.
* Generate guarded numerical kernels, preserving an R execution path for
  dynamic operations and inputs outside the specialization.
* Inspect emitted source and translation decisions before compiling.
* Compile installed package functions in their own namespaces and discover
  registered native routines across platforms.
* Fuse chains of private vector calculations, reuse unshared output buffers
  and avoid expanding compact sequences unnecessarily.
* Share unchanged branches between list versions. Keep private copies
  for interleaved edits to siblings and loops over selected positions.
* Return control to the R closure for method dispatch and explicit
  stack queries in callbacks.
* Build named lists from selected fields and read nested paths in C.
* Map field and length lookups over lists with selected forms of
  `lapply()` and `vapply()`.
* Test for missing and non-finite values in numerical loops, and combine
  missing-value tests with counts and logical summaries in one pass.
* Write logical and integer vectors and matrices without converting
  their storage. Reuse eligible unshared output vectors in typed loops.
* Keep names and array dimensions in selected single-input calculations
  and operations on complex vectors.
* Check defaults that can observe a private loop binding or change a
  previously loaded input.
* Compare warm execution times and check result equality on representative
  arguments with `accelerate()`.
* Include six executable tutorials and differential tests of R semantics,
  numeric edge cases, storage types, package calls and native interfaces.
