# Warm execution and memory measurements

The tables compare each translated function against the same function
byte-compiled by R. They measure steady-state calls with the input already
constructed. A function can save allocations and still lose on time.

## Run locally

From the repository root, with the current package installed, run

```sh
Rscript --vanilla benchmarks/run.R local.csv
Rscript --vanilla benchmarks/allocations.R
```

The timing script validates both implementations, prints the results and
writes a summary to `local.csv` and one record per round to `local-trials.csv`.
Omit the path to print results only. The allocation script needs an R build
with memory profiling. Close unrelated CPU-intensive workloads first.

## Method

* R 4.6.2 and Rtinycc 0.1.16 on x86-64 Windows 11 and Ubuntu 26.04 in WSL.
  Both runs use the same physical host. These observations are illustrative.
* The vector length is 250,000, except for the short call with 12 elements.
  The matrix is 500 by 500. The input values are deterministic.
  The labelled matrix has both row and column names. In the non-finite
  reading tests one observation in 100 cycles through `NA`, positive and
  negative infinity, and `NaN`. The integer fill increments bins from 0 to 127.
  The list tasks replace 250,000 existing entries in a nested list. One
  visits positions in reverse order. The other copies mixed values.
  The two `vapply()` inputs alternate between two repeated records in a
  list of length 250,000. Different record layouts can affect the timings.
* The script uses `compiler::cmpfun()` for the baseline and checks the exact
  answer before accepting any measurement. Each row has its own original
  computation. The order of addition in a loop can differ from `sum()`.
* Timing excludes code generation, linking, warm-up, validation, input
  preparation and batch calibration. It includes R function calls, result
  allocation and any garbage collection that occurs during a batch.
* Seven paired rounds alternate the order of the implementations. Each
  batch targets at least 50 ms. Times are divided by the number of calls
  in that batch. The table shows median milliseconds per call.
* **Ratio** is median R time divided by median C time. **Worst** compares
  the fastest R batch with the slowest C batch. C is selected only when
  that second ratio exceeds 1.10. A median improvement alone is insufficient.

## Windows

[Summary data](windows.csv) · [Individual rounds](windows-trials.csv)

| Windows workload | R ms | C ms | Ratio | Worst | Selected |
|:--|--:|--:|--:|--:|:--|
| Sum of squares in an R loop | 12.136 | 1.008 | 12.04× | 10.30× | C |
| Running filter | 23.657 | 2.228 | 10.62× | 8.72× | C |
| Dot product in an R loop | 11.329 | 1.016 | 11.15× | 7.66× | C |
| Nested loops over a matrix | 9.826 | 3.248 | 3.02× | 1.88× | C |
| Skip non-finite readings in a loop | 48.775 | 4.791 | 10.18× | 8.11× | C |
| Fill a logical vector in a loop | 35.243 | 3.167 | 11.13× | 9.01× | C |
| Fill an integer vector in a loop | 14.729 | 4.373 | 3.37× | 2.47× | C |
| Set flags in a nested list | 35.717 | 4.844 | 7.37× | 4.20× | C |
| Copy mixed list entries | 39.736 | 8.762 | 4.53× | 3.52× | C |
| Extract nested fields with `vapply()` | 209.334 | 35.136 | 5.96× | 3.90× | C |
| Read lengths with `vapply()` | 81.225 | 6.342 | 12.81× | 10.10× | C |
| Three fused vector stages | 0.957 | 0.819 | 1.17× | 0.93× | R |
| Five fused vector stages | 2.052 | 0.686 | 2.99× | 1.83× | C |
| Squared deviations on a labelled matrix | 0.680 | 0.709 | 0.96× | 0.68× | R |
| Vectorized `sum(!is.finite(x))` | 0.727 | 0.993 | 0.73× | 0.47× | R |
| Vector polynomial | 1.112 | 1.110 | 1.00× | 0.69× | R |
| Vectorized `sum(x * x)` | 0.960 | 0.950 | 1.01× | 0.36× | R |
| Vectorized `x + 1` | 0.348 | 0.535 | 0.65× | 0.46× | R |
| Fourier transform | 9.689 | 8.427 | 1.15× | 0.81× | R |
| Short length query | 0.000696 | 0.004909 | 0.14× | 0.09× | R |

## Linux in WSL

[Summary data](linux.csv) · [Individual rounds](linux-trials.csv)

| Linux workload | R ms | C ms | Ratio | Worst | Selected |
|:--|--:|--:|--:|--:|:--|
| Sum of squares in an R loop | 18.730 | 1.090 | 17.18× | 13.48× | C |
| Running filter | 36.561 | 3.308 | 11.05× | 8.87× | C |
| Dot product in an R loop | 18.263 | 1.037 | 17.62× | 15.45× | C |
| Nested loops over a matrix | 15.833 | 3.148 | 5.03× | 2.25× | C |
| Skip non-finite readings in a loop | 60.978 | 5.574 | 10.94× | 5.89× | C |
| Fill a logical vector in a loop | 66.190 | 4.647 | 14.24× | 5.85× | C |
| Fill an integer vector in a loop | 23.120 | 6.327 | 3.65× | 2.27× | C |
| Set flags in a nested list | 39.903 | 7.048 | 5.66× | 4.68× | C |
| Copy mixed list entries | 46.709 | 8.346 | 5.60× | 3.72× | C |
| Extract nested fields with `vapply()` | 183.204 | 44.616 | 4.11× | 2.96× | C |
| Read lengths with `vapply()` | 86.103 | 7.288 | 11.81× | 7.06× | C |
| Three fused vector stages | 0.915 | 0.568 | 1.61× | 0.81× | R |
| Five fused vector stages | 1.979 | 0.709 | 2.79× | 1.34× | C |
| Squared deviations on a labelled matrix | 2.409 | 1.431 | 1.68× | 1.08× | R |
| Vectorized `sum(!is.finite(x))` | 0.895 | 1.330 | 0.67× | 0.46× | R |
| Vector polynomial | 1.864 | 1.770 | 1.05× | 0.79× | R |
| Vectorized `sum(x * x)` | 1.761 | 2.496 | 0.71× | 0.53× | R |
| Vectorized `x + 1` | 1.067 | 1.310 | 0.82× | 0.54× | R |
| Fourier transform | 11.876 | 10.889 | 1.09× | 0.63× | R |
| Short length query | 0.000633 | 0.003393 | 0.19× | 0.09× | R |

## Allocation experiment

`allocations.R` counts allocations at least as large as a million doubles
after warm-up. It verifies the returned values and that the optimizations
actually executed. Local Windows and Linux runs gave the same counts.

| Calculation | Full-size allocations | Bytes in those allocations |
|:--|--:|--:|
| Fill with separate generated buffers | 2 | 16,000,096 |
| Fill with guarded reuse | 1 | 8,000,048 |
| Three original R stages | 3 | 24,000,144 |
| Three fused stages returning a vector | 1 | 8,000,048 |
| Fused stages returning a maximum | 0 | 0 |

With a four-byte threshold per element, counting missing observations
with `sum(is.na(x))` allocated one million-element logical vector in R
and zero in the combined loop. Explicit loops filling fresh logical and
integer outputs each allocated one full-size result.

### Sharing in nested lists

Three edits to metadata kept the same address for the million-element
payload, as checked by `tracemem()`. There were zero payload-sized
allocations. Separately, changing three cells **inside** a million-entry
list required one full-width list copy when adjacent edits shared a path.
Inserting intervening statements forced three separate kernels and three
full-width copies. The R reference made one full-width copy. The script
checks the results and reports all three counts. It also checks that
visiting a sibling between two edits to the wide list still requires
only one copy of that list.

Smaller allocations, working memory in native libraries and peak process
memory are outside this metric. See [the memory tutorial](../docs/articles/memory.md)
for the source of each saving.
