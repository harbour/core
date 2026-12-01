# hbnumpy

NumPy-like numeric arrays for Harbour, written in plain C with no
external dependencies (works everywhere Harbour works, including
Android and 32/64-bit Windows).

```harbour
#require "hbnumpy"

PROCEDURE Main()
   LOCAL m := nd_FromArray( { { 4, 7 }, { 2, 6 } } )

   ? nd_ToString( nd_Inv( m ) )            // [[0.6, -0.7], [-0.2, 0.4]]
   ? nd_Mean( nd_RandN( 1000000 ) )        // about 0

   m := NDArray( { { 1, 2 }, { 3, 4 } } )  // object interface
   ? ( m * 2 + 1 ):ToString()              // [[3, 5], [7, 9]]
   ? m:T:MatMul( m ):Sum()                 // 58
   RETURN
```

Build: `hbmk2 myprog.prg hbnumpy.hbc` or `#require "hbnumpy"` in the source.

## What is included

| Area | Functions |
|---|---|
| Creation | nd_Create, Zeros, Ones, Eye, FromArray, ToArray, Range, Linspace, Copy, ToString, Val, Str |
| Access, shape | nd_Get, Set, Fill, Slice, Take, Where, Compress, Reshape, Flatten, Transpose, Concat, Shape, NDim, Size, Len |
| Arithmetic | nd_Add, Sub, Mul, Div, Power, Mod, Maximum, Minimum, GT/GE/LT/LE/EQ/NE, Round, Clip, IsClose, AllClose, ArrayEqual |
| Math | nd_Sqrt, Exp, Log, Log10, Log2, Sin, Cos, Tan, ArcSin, ArcCos, ArcTan, Sinh, Cosh, Tanh, Abs, Floor, Ceil, Trunc, Sign, Negative, Square, Reciprocal |
| Reductions | nd_Sum, Prod, Mean, Min, Max, ArgMin, ArgMax, Var, Std, All, Any, CountNonZero, Nan* variants, CountValid, MatMul, Dot, Outer |
| Linear algebra | nd_Det, Solve, Inv, MatrixPower, LU, Cholesky, QR, Eig, EigVals, EigH, EigValsH, SVD, Pinv, LstSq, MatrixRank, Cond, Norm, Trace, Diag, Triu, Tril |
| Sorting, statistics | nd_Sort, ArgSort, SearchSorted, Unique, CumSum, CumProd, Diff, Median, Percentile, Quantile, Ptp, Histogram, Digitize, Bincount, Cov, Corrcoef, Average, IsNaN, IsInf, IsFinite, NanToNum |
| Random | nd_Seed, Rand, Uniform, RandInt, RandN, Normal, LogNormal, Exponential, Gamma, Beta, ChiSquare, Poisson, Binomial, Permutation, Shuffle, Choice |
| Text / CSV | nd_FromText, LoadTxt, ToText, SaveTxt |
| Fourier | nd_FFT, IFFT, RFFT, IRFFT, FFT2, IFFT2, FFTFreq, RFFTFreq, FFTShift, IFFTShift, CAbs, Angle, Convolve, Correlate |
| Polynomials | nd_PolyVal, PolyFit, Roots, PolyDer, PolyInt, PolyAdd, PolySub, PolyMul, PolyDiv |
| Class | NDArray(), TNDArray |

Full reference with syntax and examples: `doc/en/*.txt` (hbdoc format).

## Rules (differences from NumPy)

- **Indexes and axes are 1-based**, as everywhere in Harbour. Negative
  index counts from the end (-1 is the last element). For a matrix,
  axis 1 means "down the rows" (result per column), axis 2 "along
  rows" (result per row).
- **Ranges include the end**: `nd_Range( 1, 5 )` is `[1, 2, 3, 4, 5]`,
  `nd_Slice( a, { 2, 4 } )` takes elements 2, 3 and 4 (like FOR..NEXT).
  Positions returned by ArgSort, ArgMax, SearchSorted, Digitize... are
  1-based.
- **Every function returns a new array**. There are no views; only
  `nd_Set()` and `nd_Fill()` change an array in place. Assigning an ND
  array to another variable does not copy it - use `nd_Copy()`.
- **One element type**: C `double`. Logical results (comparisons,
  IsNaN...) are arrays of 0 and 1.
- **Complex numbers** are pairs of real arrays `{ re, im }` (FFT, Eig,
  Roots).
- **Broadcasting** works as in NumPy for all element-wise functions:
  `nd_Add( matrix, row )`, `nd_Mul( a, 2 )`, `nd_Sub( 10, a )`.
- **NaN and infinity** do not raise errors: `nd_Div( a, 0 )` gives inf
  or nan. Missing CSV values are read as NaN. `nd_Nan*()` functions
  ignore NaN; `nd_ToString()` and `nd_ToText()` print `nan`, `inf`, `-inf`.
- **Errors** (bad arguments, different shapes, singular matrix) raise
  normal Harbour run-time errors.
- **Rounding** of halves is away from zero (`Round()` behavior), NumPy
  rounds halves to even. `nd_Mod()` follows NumPy (sign of divisor).
- **Random numbers** use xoshiro256** with separate state per thread;
  `nd_RandInt( 1, 6 )` includes both ends.

## TNDArray class

`NDArray( x )` wraps an ND array in an object. Every `nd_Name( a, ... )`
is available as `o:Name( ... )`, ND results come back as objects:

```harbour
o := NDArray( { 3, 1, 2 } )
? o:Sort():CumSum():ToString()    // [1, 3, 6]
? ( o - o:Mean() ):Abs():Max()    // 1
? o[ 1 ]                          // 3
o[ 1 ] := 10
```

Operators `+ - * / % ^ < <= > >=` work element by element; `o:T` is the
transpose and `o:pND` the plain ND array. All `nd_*()` functions also
accept TNDArray objects.

Limits of Harbour operator overloading:
- a number on the left (`2 * o`) and unary minus (`-o`) are not
  possible - write `o * 2` and `o:Negative()`;
- `==` and `!=` are not overloaded (so that `o == NIL` keeps working) -
  use `o:EQ( x )`, `o:NE( x )`;
- `o[ i ][ j ] := x` changes only a copy - use `o:Set( i, j, x )`.

## Performance (32-bit mingw build, slow machine)

| Operation | Time |
|---|---|
| nd_Sort, 1M values | 0.24 s (ASort 1.0 s) |
| nd_Median, 1M values | 0.04 s |
| nd_Rand, 1M values | 0.02 s |
| nd_FFT, 2^20 values | 0.4 s (other lengths about 6x slower) |
| nd_Inv / nd_SVD / nd_Eig, 200x200 | 0.02 / 0.23 / 0.19 s |
| nd_SaveTxt / nd_LoadTxt, 1M numbers with 2 decimals | 0.2 / 0.13 s |

## Tests

- `tests/test.prg` - unit tests (set `HBNUMPY_SEED` to change the
  random seed).
- `tests/docex.prg` - runs every example from `doc/en/*.txt` and checks
  the result shown after `// -->`; it is generated from the
  documentation, so the documented results are verified.
- `tests/classmin.prg` - minimal program using only class methods
  (link check).
