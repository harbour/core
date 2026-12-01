/* hbnumpy tests + speed comparison with plain Harbour arrays */

#require "hbnumpy"

STATIC s_nPass := 0, s_nFail := 0

PROCEDURE Main()
   LOCAL a, b, c, m, x, aH, t, i, nSum, n := 2000000

   /* --- 1D basics --- */
   a := nd_FromArray( { 1, 2, 3, 4 } )
   b := nd_Create( 4, 10 )
   Check( "IsND", nd_IsND( a ), .T. )
   Check( "IsND array", nd_IsND( { 1 } ), .F. )
   Check( "Len", nd_Len( a ), 4 )
   Check( "ToString", nd_ToString( a ), "[1, 2, 3, 4]" )
   Check( "Add", nd_ToString( nd_Add( a, b ) ), "[11, 12, 13, 14]" )
   Check( "Sub scalar", nd_Sum( nd_Sub( a, 1 ) ), 6 )
   Check( "scalar - array", nd_ToString( nd_Sub( 10, a ) ), "[9, 8, 7, 6]" )
   Check( "Dot 1D", nd_Dot( a, a ), 30 )
   Check( "Mean", nd_Mean( a ), 2.5 )
   Check( "Var", nd_Var( a ), 1.25 )
   Check( "Var ddof=1", Round( nd_Var( a, NIL, 1 ), 6 ), Round( 5 / 3, 6 ) )
   Check( "Std", Round( nd_Std( a ), 6 ), Round( Sqrt( 1.25 ), 6 ) )
   Check( "Mean empty", nd_Mean( nd_Zeros( 0 ) ), NIL )
   Check( "Range", nd_ToString( nd_Range( 1, 2, 0.5 ) ), "[1, 1.5, 2]" )
   Check( "Linspace", nd_ToString( nd_Linspace( 0, 1, 5 ) ), "[0, 0.25, 0.5, 0.75, 1]" )
   Check( "ArgMax", nd_ArgMax( nd_FromArray( { 3, 9, 2 } ) ), 2 )
   Check( "Prod", nd_Prod( a ), 24 )
   Check( "negative index", nd_Get( a, -1 ), 4 )

   /* --- matrices --- */
   m := nd_FromArray( { { 1, 2 }, { 3, 4 } } )
   Check( "Shape", hb_ValToExp( nd_Shape( m ) ), "{2, 2}" )
   Check( "NDim", nd_NDim( m ), 2 )
   Check( "Size", nd_Size( m ), 4 )
   Check( "Get r,c", nd_Get( m, 2, 1 ), 3 )
   Check( "Get row", nd_ToString( nd_Get( m, 2 ) ), "[3, 4]" )
   Check( "ToArray nested", hb_ValToExp( nd_ToArray( m ) ), "{{1.00, 2.00}, {3.00, 4.00}}" )
   Check( "MatMul", nd_ToString( nd_MatMul( m, nd_FromArray( { { 5, 6 }, { 7, 8 } } ) ) ), "[[19, 22], [43, 50]]" )
   Check( "MatMul mat x vec", nd_ToString( nd_MatMul( m, nd_FromArray( { 1, 1 } ) ) ), "[3, 7]" )
   Check( "Transpose", nd_ToString( nd_Transpose( m ) ), "[[1, 3], [2, 4]]" )
   Check( "Eye", nd_ToString( nd_Eye( 2 ) ), "[[1, 0], [0, 1]]" )
   Check( "Reshape", nd_ToString( nd_Reshape( nd_Range( 1, 6 ), { 2, -1 } ) ), "[[1, 2, 3], [4, 5, 6]]" )
   Check( "Flatten", nd_ToString( nd_Flatten( m ) ), "[1, 2, 3, 4]" )
   Check( "Sum axis1 (cols)", nd_ToString( nd_Sum( m, 1 ) ), "[4, 6]" )
   Check( "Sum axis2 (rows)", nd_ToString( nd_Sum( m, 2 ) ), "[3, 7]" )
   Check( "Max axis2", nd_ToString( nd_Max( m, 2 ) ), "[2, 4]" )
   Check( "Sum all", nd_Sum( m ), 10 )

   /* broadcasting: matrix + row, matrix * column */
   Check( "Broadcast row", nd_ToString( nd_Add( m, nd_FromArray( { 10, 20 } ) ) ), "[[11, 22], [13, 24]]" )
   Check( "Broadcast col", nd_ToString( nd_Mul( m, nd_FromArray( { { 1 }, { 10 } } ) ) ), "[[1, 2], [30, 40]]" )
   Check( "Bad broadcast -> RTE", Err( {|| nd_Add( m, nd_FromArray( { 1, 2, 3 } ) ) } ), 3012 )

   /* slicing */
   c := nd_Reshape( nd_Range( 1, 12 ), { 3, 4 } )   /* [[1..4],[5..8],[9..12]] */
   Check( "Slice col", nd_ToString( nd_Slice( c, NIL, 2 ) ), "[2, 6, 10]" )
   Check( "Slice block", nd_ToString( nd_Slice( c, { 2, 3 }, { 2, 3 } ) ), "[[6, 7], [10, 11]]" )
   Check( "Slice step", nd_ToString( nd_Slice( c, 1, { 1, -1, 2 } ) ), "[1, 3]" )
   Check( "Slice reverse", nd_ToString( nd_Slice( c, 1, { NIL, NIL, -1 } ) ), "[4, 3, 2, 1]" )
   Check( "Slice scalar", nd_Slice( c, 3, 4 ), 12 )
   Check( "Concat axis1", nd_ToString( nd_Concat( m, m ) ), "[[1, 2], [3, 4], [1, 2], [3, 4]]" )
   Check( "Concat axis2", nd_ToString( nd_Concat( m, m, 2 ) ), "[[1, 2, 1, 2], [3, 4, 3, 4]]" )

   /* set */
   x := nd_Copy( m )
   nd_Set( x, 1, 2, 99 )
   Check( "Set r,c", nd_Get( x, 1, 2 ), 99 )
   nd_Set( x, 2, 0 )
   Check( "Set row", nd_ToString( x ), "[[1, 99], [0, 0]]" )
   Check( "Copy independent", nd_Get( m, 1, 2 ), 2 )

   /* math, comparisons, where */
   Check( "Sqrt", nd_ToString( nd_Sqrt( nd_FromArray( { 4, 9 } ) ) ), "[2, 3]" )
   Check( "Power", nd_ToString( nd_Power( a, 2 ) ), "[1, 4, 9, 16]" )
   Check( "Mod (python sign)", nd_ToString( nd_Mod( nd_FromArray( { -7, 7 } ), 3 ) ), "[2, 1]" )
   Check( "Abs", nd_ToString( nd_Abs( nd_FromArray( { -1.5, 2 } ) ) ), "[1.5, 2]" )
   Check( "Round", nd_ToString( nd_Round( nd_FromArray( { 1.25, -2.5 } ), 1 ) ), "[1.3, -2.5]" )
   Check( "GT mask", nd_ToString( nd_GT( a, 2 ) ), "[0, 0, 1, 1]" )
   Check( "Where", nd_ToString( nd_Where( nd_GT( a, 2 ), a, 0 ) ), "[0, 0, 3, 4]" )
   Check( "Compress", nd_ToString( nd_Compress( a, nd_GT( a, 2 ) ) ), "[3, 4]" )
   Check( "CountNonZero", nd_CountNonZero( nd_GT( a, 1 ) ), 3 )
   Check( "Any", nd_Any( nd_GT( a, 3 ) ), .T. )
   Check( "All", nd_All( nd_GT( a, 3 ) ), .F. )
   Check( "Clip", nd_ToString( nd_Clip( a, 2, 3 ) ), "[2, 2, 3, 3]" )
   Check( "Outer", nd_ToString( nd_Outer( nd_FromArray( { 1, 2 } ), nd_FromArray( { 1, 10 } ) ) ), "[[1, 10], [2, 20]]" )

   /* scientific (E) notation */
   Check( "nd_Val E-36", nd_Val( "4.33E-36" ) * ( 10 ^ 36 ), 4.33 )
   Check( "nd_Val e+5", nd_Val( "4.33e+5" ), 433000 )
   Check( "nd_Val plain", nd_Val( "  -12.5" ), -12.5 )
   Check( "nd_Val junk", nd_Val( "abc" ), 0 )
   Check( "nd_Str tiny", nd_Str( nd_Val( "4.33E-36" ) ), "4.33e-36" )
   Check( "nd_Str big", nd_Str( 1.5 * ( 10 ^ 20 ) ), "1.5e+20" )
   Check( "nd_Str normal", nd_Str( 123.456 ), "123.456" )
   Check( "ToString tiny", nd_ToString( nd_FromArray( { nd_Val( "4.33E-36" ) } ) ), "[4.33e-36]" )

   /* errors */
   Check( "Get out of range -> RTE", Err( {|| nd_Get( a, 5 ) } ), 1132 )
   Check( "FromArray ragged -> RTE", Err( {|| nd_FromArray( { { 1, 2 }, { 3 } } ) } ), 3012 )
   Check( "MatMul shapes -> RTE", Err( {|| nd_MatMul( m, nd_FromArray( { 1, 2, 3 } ) ) } ), 3012 )

   TestLinAlg()
   TestStats()
   TestRandom()
   TestSortFast()
   TestNaN()
   TestIO()
   TestFFT()
   TestEig()
   TestClass()

   /* GC: create many arrays, memory must be released */
   FOR i := 1 TO 2000
      x := nd_Create( { 100, 100 }, i )
   NEXT
   Check( "GC loop", nd_Sum( x ), 10000 * 2000 )

   ? "passed:", hb_ntos( s_nPass ), " failed:", hb_ntos( s_nFail )
   ?

   /* speed: sum of a*a over 2M elements */
   aH := Array( n )
   FOR i := 1 TO n
      aH[ i ] := i * 0.5
   NEXT
   t := hb_MilliSeconds()
   nSum := 0
   FOR i := 1 TO n
      nSum += aH[ i ] * aH[ i ]
   NEXT
   ? "Harbour array sum(a*a), 2M:", hb_ntos( hb_MilliSeconds() - t ), "ms"
   a := nd_FromArray( aH )
   t := hb_MilliSeconds()
   x := nd_Dot( a, a )
   ? "hbnumpy nd_Dot(a,a),    2M:", hb_ntos( hb_MilliSeconds() - t ), "ms", ;
      iif( Abs( x - nSum ) / nSum < 0.000000001, "(same result)", "(RESULT DIFFERS!)" )

   /* matrix multiply 200x200 */
   m := nd_Reshape( nd_Range( 1, 40000 ), { 200, 200 } )
   t := hb_MilliSeconds()
   x := nd_MatMul( m, m )
   ? "hbnumpy MatMul 200x200:    ", hb_ntos( hb_MilliSeconds() - t ), "ms", ;
      "(shape " + hb_ValToExp( nd_Shape( x ) ) + ")"

   /* linear algebra on bigger random-like matrices (deterministic values) */
   m := nd_Add( nd_Sin( nd_Reshape( nd_Range( 1, 40000 ), { 200, 200 } ) ), nd_Mul( nd_Eye( 200 ), 5 ) )
   t := hb_MilliSeconds()
   x := nd_Inv( m )
   ? "hbnumpy Inv 200x200:       ", hb_ntos( hb_MilliSeconds() - t ), "ms", ;
      "(max |A@Inv-I| = " + nd_Str( nd_Max( nd_Abs( nd_Sub( nd_MatMul( m, x ), nd_Eye( 200 ) ) ) ), 3 ) + ")"
   m := nd_Add( m, nd_Transpose( m ) )   /* symmetric */
   t := hb_MilliSeconds()
   x := nd_EigH( m )
   ? "hbnumpy EigH 200x200:      ", hb_ntos( hb_MilliSeconds() - t ), "ms", ;
      "(max |A@V-V*w| = " + nd_Str( nd_Max( nd_Abs( nd_Sub( nd_MatMul( m, x[ 2 ] ), nd_Mul( x[ 2 ], x[ 1 ] ) ) ) ), 3 ) + ")"
   t := hb_MilliSeconds()
   x := nd_SVD( m )
   ? "hbnumpy SVD 200x200:       ", hb_ntos( hb_MilliSeconds() - t ), "ms", ;
      "(max |U@S@Vt-A| = " + nd_Str( nd_Max( nd_Abs( nd_Sub( nd_MatMul( nd_MatMul( x[ 1 ], nd_Diag( x[ 2 ] ) ), x[ 3 ] ), m ) ) ), 3 ) + ")"

   ErrorLevel( iif( s_nFail == 0, 0, 1 ) )

   RETURN

STATIC PROCEDURE TestLinAlg()
   LOCAL a, b, x, r, q, l, u, s, vt, w, v, p
   LOCAL m := nd_FromArray( { { 1, 2 }, { 3, 4 } } )

   /* determinant, inverse, solve */
   a := nd_FromArray( { { 4, 3 }, { 6, 3 } } )
   Check( "Det", nd_Det( a ), -6 )
   Check( "Inv", Near( nd_Inv( a ), nd_FromArray( { { -0.5, 0.5 }, { 1, -4 / 6 } } ) ), .T. )
   Check( "A @ Inv(A) = I", Near( nd_MatMul( a, nd_Inv( a ) ), nd_Eye( 2 ) ), .T. )
   x := nd_Solve( nd_FromArray( { { 3, 1 }, { 1, 2 } } ), nd_FromArray( { 9, 8 } ) )
   Check( "Solve", Near( x, nd_FromArray( { 2, 3 } ) ), .T. )
   x := nd_Solve( a, nd_Eye( 2 ) )
   Check( "Solve matrix RHS", Near( x, nd_Inv( a ) ), .T. )
   Check( "Det singular", nd_Det( nd_FromArray( { { 1, 2 }, { 2, 4 } } ) ), 0 )
   Check( "Inv singular -> RTE", Err( {|| nd_Inv( nd_FromArray( { { 1, 2 }, { 2, 4 } } ) ) } ), 3014 )
   Check( "Det non-square -> RTE", Err( {|| nd_Det( nd_Ones( { 2, 3 } ) ) } ), 3012 )
   Check( "Det 3x3 pivot", nd_Det( nd_FromArray( { { 0, 2, 1 }, { 1, 1, 1 }, { 2, 1, 0 } } ) ), 3 )

   /* LU: A = P @ L @ U */
   a := nd_FromArray( { { 0, 2, 1 }, { 1, 1, 1 }, { 2, 1, 0 } } )
   r := nd_LU( a )
   Check( "LU P@L@U = A", Near( nd_MatMul( nd_MatMul( r[ 1 ], r[ 2 ] ), r[ 3 ] ), a ), .T. )
   Check( "LU L lower", Near( nd_Tril( r[ 2 ] ), r[ 2 ] ), .T. )
   Check( "LU U upper", Near( nd_Triu( r[ 3 ] ), r[ 3 ] ), .T. )

   /* matrix power */
   p := nd_FromArray( { { 1, 1 }, { 1, 0 } } )
   Check( "MatrixPower 10 (Fibonacci)", nd_ToString( nd_MatrixPower( p, 10 ) ), "[[89, 55], [55, 34]]" )
   Check( "MatrixPower 0", nd_ToString( nd_MatrixPower( p, 0 ) ), "[[1, 0], [0, 1]]" )
   Check( "MatrixPower -1", Near( nd_MatrixPower( p, -1 ), nd_Inv( p ) ), .T. )

   /* Cholesky */
   a := nd_FromArray( { { 4, 2 }, { 2, 3 } } )
   l := nd_Cholesky( a )
   Check( "Cholesky L", Near( l, nd_FromArray( { { 2, 0 }, { 1, Sqrt( 2 ) } } ) ), .T. )
   Check( "Cholesky L@Lt = A", Near( nd_MatMul( l, nd_Transpose( l ) ), a ), .T. )
   Check( "Cholesky not PD -> RTE", Err( {|| nd_Cholesky( nd_FromArray( { { 1, 2 }, { 2, 1 } } ) ) } ), 3014 )

   /* QR (tall and wide) */
   a := nd_FromArray( { { 1, 2 }, { 3, 4 }, { 5, 6 } } )
   r := nd_QR( a )
   q := r[ 1 ]
   Check( "QR shapes", hb_ValToExp( { nd_Shape( q ), nd_Shape( r[ 2 ] ) } ), "{{3, 2}, {2, 2}}" )
   Check( "QR Q@R = A", Near( nd_MatMul( q, r[ 2 ] ), a ), .T. )
   Check( "QR Qt@Q = I", Near( nd_MatMul( nd_Transpose( q ), q ), nd_Eye( 2 ) ), .T. )
   Check( "QR R upper", Near( nd_Triu( r[ 2 ] ), r[ 2 ] ), .T. )
   b := nd_Transpose( a )
   r := nd_QR( b )
   Check( "QR wide Q@R = A", Near( nd_MatMul( r[ 1 ], r[ 2 ] ), b ), .T. )

   /* symmetric eigenproblem */
   a := nd_FromArray( { { 2, 1 }, { 1, 2 } } )
   r := nd_EigH( a )
   w := r[ 1 ]
   v := r[ 2 ]
   Check( "EigH values", Near( w, nd_FromArray( { 1, 3 } ) ), .T. )
   Check( "EigH A@V = V*w", Near( nd_MatMul( a, v ), nd_Mul( v, w ) ), .T. )
   Check( "EigH V orthonormal", Near( nd_MatMul( nd_Transpose( v ), v ), nd_Eye( 2 ) ), .T. )
   a := nd_FromArray( { { 4, 1, 2 }, { 1, 3, 0 }, { 2, 0, 5 } } )
   r := nd_EigH( a )
   Check( "EigH 3x3 A@V = V*w", Near( nd_MatMul( a, r[ 2 ] ), nd_Mul( r[ 2 ], r[ 1 ] ) ), .T. )
   Check( "EigH sum = trace", Abs( nd_Sum( r[ 1 ] ) - nd_Trace( a ) ) < 0.000000001, .T. )
   Check( "EigValsH", Near( nd_EigValsH( a ), r[ 1 ] ), .T. )

   /* SVD */
   a := nd_FromArray( { { 3, 2, 2 }, { 2, 3, -2 } } )
   r := nd_SVD( a )
   u := r[ 1 ]
   s := r[ 2 ]
   vt := r[ 3 ]
   Check( "SVD values", Near( s, nd_FromArray( { 5, 3 } ) ), .T. )
   Check( "SVD U@diag(S)@Vt = A", Near( nd_MatMul( nd_MatMul( u, nd_Diag( s ) ), vt ), a ), .T. )
   Check( "SVD Ut@U = I", Near( nd_MatMul( nd_Transpose( u ), u ), nd_Eye( 2 ) ), .T. )
   b := nd_Transpose( a )
   r := nd_SVD( b )
   Check( "SVD tall U@diag(S)@Vt = A", Near( nd_MatMul( nd_MatMul( r[ 1 ], nd_Diag( r[ 2 ] ) ), r[ 3 ] ), b ), .T. )
   Check( "SVD tall shapes", hb_ValToExp( { nd_Shape( r[ 1 ] ), nd_Shape( r[ 2 ] ), nd_Shape( r[ 3 ] ) } ), "{{3, 2}, {2}, {2, 2}}" )

   /* pseudo inverse, least squares, rank, cond */
   a := nd_FromArray( { { 1, 2 }, { 3, 4 }, { 5, 6 } } )
   Check( "Pinv@A = I", Near( nd_MatMul( nd_Pinv( a ), a ), nd_Eye( 2 ) ), .T. )
   Check( "Pinv square = Inv", Near( nd_Pinv( m ), nd_Inv( m ) ), .T. )
   a := nd_FromArray( { { 0, 1 }, { 1, 1 }, { 2, 1 }, { 3, 1 } } )
   x := nd_LstSq( a, nd_FromArray( { 1, 3, 5, 7 } ) )   /* y = 2x + 1 */
   Check( "LstSq line fit", Near( x, nd_FromArray( { 2, 1 } ) ), .T. )
   Check( "MatrixRank singular", nd_MatrixRank( nd_FromArray( { { 1, 2 }, { 2, 4 } } ) ), 1 )
   Check( "MatrixRank eye", nd_MatrixRank( nd_Eye( 3 ) ), 3 )
   Check( "Cond eye", nd_Cond( nd_Eye( 3 ) ), 1 )

   /* norms and helpers */
   Check( "Norm vector", nd_Norm( nd_FromArray( { 3, 4 } ) ), 5 )
   Check( "Norm vector 1", nd_Norm( nd_FromArray( { 3, -4 } ), 1 ), 7 )
   Check( "Norm vector inf", nd_Norm( nd_FromArray( { 3, -4 } ), "inf" ), 4 )
   Check( "Norm fro", nd_Norm( m ), Sqrt( 30 ) )
   Check( "Norm matrix 1", nd_Norm( m, 1 ), 6 )
   Check( "Norm matrix inf", nd_Norm( m, "inf" ), 7 )
   Check( "Norm matrix 2", Round( nd_Norm( m, 2 ), 7 ), 5.4649857 )
   Check( "Trace", nd_Trace( m ), 5 )
   Check( "Diag of matrix", nd_ToString( nd_Diag( m ) ), "[1, 4]" )
   Check( "Diag of vector", nd_ToString( nd_Diag( nd_FromArray( { 1, 2 } ) ) ), "[[1, 0], [0, 2]]" )
   Check( "Triu", nd_ToString( nd_Triu( m ) ), "[[1, 2], [0, 4]]" )
   Check( "Tril -1", nd_ToString( nd_Tril( m, -1 ) ), "[[0, 0], [3, 0]]" )

   RETURN

STATIC PROCEDURE TestStats()
   LOCAL d := nd_FromArray( { 3, 1, 4, 1, 5, 9, 2, 6 } )
   LOCAL t := nd_Range( 1, 10 )
   LOCAL m := nd_FromArray( { { 1, 5, 3 }, { 4, 2, 6 } } )
   LOCAL x := nd_FromArray( { 1, 2, 3, 4 } ), r, nan

   /* sorting */
   Check( "Sort", nd_ToString( nd_Sort( d ) ), "[1, 1, 2, 3, 4, 5, 6, 9]" )
   Check( "ArgSort stable", nd_ToString( nd_ArgSort( d ) ), "[2, 4, 7, 1, 3, 5, 8, 6]" )
   Check( "Take(ArgSort) = Sort", nd_ToString( nd_Take( d, nd_ArgSort( d ) ) ), nd_ToString( nd_Sort( d ) ) )
   Check( "Take array idx", nd_ToString( nd_Take( d, { 1, -1 } ) ), "[3, 6]" )
   Check( "Sort matrix last axis", nd_ToString( nd_Sort( m ) ), "[[1, 3, 5], [2, 4, 6]]" )
   Check( "Sort matrix axis 1", nd_ToString( nd_Sort( m, 1 ) ), "[[1, 2, 3], [4, 5, 6]]" )
   Check( "ArgSort matrix axis 1", nd_ToString( nd_ArgSort( m, 1 ) ), "[[1, 2, 1], [2, 1, 2]]" )
   Check( "SearchSorted left", nd_SearchSorted( nd_FromArray( { 1, 2, 2, 3 } ), 2 ), 2 )
   Check( "SearchSorted right", nd_SearchSorted( nd_FromArray( { 1, 2, 2, 3 } ), 2, "right" ), 4 )
   Check( "SearchSorted ends", nd_ToString( nd_SearchSorted( nd_FromArray( { 1, 2, 2, 3 } ), nd_FromArray( { 0, 2.5, 5 } ) ) ), "[1, 4, 5]" )
   Check( "Unique", nd_ToString( nd_Unique( nd_FromArray( { 3, 1, 3, 2, 1, 3 } ) ) ), "[1, 2, 3]" )
   r := nd_Unique( nd_FromArray( { 3, 1, 3, 2, 1, 3 } ), .T. )
   Check( "Unique counts", nd_ToString( r[ 2 ] ), "[2, 1, 3]" )

   /* order statistics */
   Check( "Median even", nd_Median( d ), 3.5 )
   Check( "Median odd", nd_Median( nd_FromArray( { 5, 1, 3 } ) ), 3 )
   Check( "Median axis 2", nd_ToString( nd_Median( m, 2 ) ), "[3, 4]" )
   Check( "Median axis 1", nd_ToString( nd_Median( m, 1 ) ), "[2.5, 3.5, 4.5]" )
   Check( "Percentile 25", nd_Percentile( t, 25 ), 3.25 )
   Check( "Percentile 0/100", { nd_Percentile( t, 0 ), nd_Percentile( t, 100 ) }[ 1 ] + nd_Percentile( t, 100 ), 11 )
   Check( "Percentile many", nd_ToString( nd_Percentile( t, { 25, 50, 75 } ) ), "[3.25, 5.5, 7.75]" )
   Check( "Quantile", nd_Quantile( t, 0.25 ), 3.25 )
   Check( "Percentile many axis", nd_ToString( nd_Percentile( m, { 0, 100 }, 2 ) ), "[[1, 2], [5, 6]]" )
   Check( "Percentile >100 -> RTE", Err( {|| nd_Percentile( t, 101 ) } ), 3012 )
   nan := nd_Div( nd_Zeros( 1 ), 0 )   /* 0/0 */
   Check( "Median with NaN", IsNaN( nd_Median( nd_Concat( x, nan ) ) ), .T. )
   Check( "Sort NaN last", IsNaN( nd_Get( nd_Sort( nd_Concat( nan, x ) ), -1 ) ), .T. )
   Check( "Median empty", nd_Median( nd_Zeros( 0 ) ), NIL )
   Check( "Ptp", nd_Ptp( nd_FromArray( { 3, 1, 4 } ) ), 3 )
   Check( "Ptp axis 2", nd_ToString( nd_Ptp( m, 2 ) ), "[4, 4]" )

   /* cumulative, diff */
   Check( "CumSum", nd_ToString( nd_CumSum( x ) ), "[1, 3, 6, 10]" )
   Check( "CumProd", nd_ToString( nd_CumProd( x ) ), "[1, 2, 6, 24]" )
   Check( "CumSum matrix flat", nd_ToString( nd_CumSum( nd_Reshape( x, { 2, 2 } ) ) ), "[1, 3, 6, 10]" )
   Check( "CumSum axis 1", nd_ToString( nd_CumSum( nd_Reshape( x, { 2, 2 } ), 1 ) ), "[[1, 2], [4, 6]]" )
   Check( "Diff", nd_ToString( nd_Diff( nd_FromArray( { 1, 4, 9, 16 } ) ) ), "[3, 5, 7]" )
   Check( "Diff 2", nd_ToString( nd_Diff( nd_FromArray( { 1, 4, 9, 16 } ), 2 ) ), "[2, 2]" )
   Check( "Diff matrix", nd_ToString( nd_Diff( nd_FromArray( { { 1, 2, 4 }, { 1, 3, 9 } } ) ) ), "[[1, 2], [2, 6]]" )

   /* histogram, digitize, bincount */
   r := nd_Histogram( nd_FromArray( { 1, 2, 2, 3, 3, 3, 4 } ), 3 )
   Check( "Histogram counts", nd_ToString( r[ 1 ] ), "[1, 2, 4]" )
   Check( "Histogram edges", nd_ToString( r[ 2 ] ), "[1, 2, 3, 4]" )
   r := nd_Histogram( nd_FromArray( { 1, 5, 10, 11 } ), 2, { 0, 10 } )
   Check( "Histogram range", nd_ToString( r[ 1 ] ), "[1, 2]" )
   r := nd_Histogram( nd_FromArray( { 1, 5, 10 } ), nd_FromArray( { 0, 2, 10 } ) )
   Check( "Histogram edges in", nd_ToString( r[ 1 ] ), "[1, 2]" )
   Check( "Digitize", nd_ToString( nd_Digitize( nd_FromArray( { 0.5, 1, 2.5, 4 } ), nd_FromArray( { 1, 2, 3 } ) ) ), "[1, 2, 3, 4]" )
   Check( "Bincount", nd_ToString( nd_Bincount( nd_FromArray( { 0, 1, 1, 3 } ) ) ), "[1, 2, 0, 1]" )
   Check( "Bincount non-int -> RTE", Err( {|| nd_Bincount( nd_FromArray( { 1.5 } ) ) } ), 3012 )

   /* covariance, correlation, average */
   Check( "Cov var", Round( nd_Cov( x ), 6 ), Round( 5 / 3, 6 ) )
   Check( "Cov matrix", Near( nd_Cov( x, nd_Mul( x, 2 ) ), nd_FromArray( { { 5 / 3, 10 / 3 }, { 10 / 3, 20 / 3 } } ) ), .T. )
   Check( "Cov ddof 0", nd_Cov( x, NIL, 0 ), 1.25 )
   Check( "Corrcoef +1", Near( nd_Corrcoef( x, nd_Mul( x, 2 ) ), nd_Ones( { 2, 2 } ) ), .T. )
   Check( "Corrcoef -1", nd_ToString( nd_Corrcoef( x, nd_FromArray( { 4, 3, 2, 1 } ) ) ), "[[1, -1], [-1, 1]]" )
   Check( "Corrcoef rows", nd_ToString( nd_Corrcoef( nd_FromArray( { { 1, 2, 3 }, { 3, 2, 1 } } ) ) ), "[[1, -1], [-1, 1]]" )
   Check( "Average weights", nd_Average( nd_FromArray( { 1, 2, 3 } ), nd_FromArray( { 3, 1, 0 } ) ), 1.25 )
   Check( "Average plain", nd_Average( nd_FromArray( { 1, 2, 3 } ) ), 2 )
   Check( "Average axis 1", nd_ToString( nd_Average( nd_FromArray( { { 1, 2 }, { 3, 4 } } ), NIL, 1 ) ), "[2, 3]" )

   RETURN

STATIC PROCEDURE TestRandom()
   LOCAL a, b, x, c, n := 200000

   /* reproducibility */
   nd_Seed( 42 )
   a := nd_Rand( 5 )
   nd_Seed( 42 )
   b := nd_Rand( 5 )
   Check( "Seed repeatable", nd_ToString( a ), nd_ToString( b ) )
   nd_Seed( 43 )
   Check( "Seed differs", nd_ToString( nd_Rand( 5 ) ) == nd_ToString( a ), .F. )
   nd_Seed( iif( Empty( GetEnv( "HBNUMPY_SEED" ) ), 2026, Val( GetEnv( "HBNUMPY_SEED" ) ) ) )

   /* shapes and scalars */
   Check( "Rand shape", hb_ValToExp( nd_Shape( nd_Rand( { 2, 3 } ) ) ), "{2, 3}" )
   Check( "Rand scalar", ValType( nd_Rand() ), "N" )
   Check( "RandN scalar", ValType( nd_RandN() ), "N" )
   Check( "Choice scalar", ValType( nd_Choice( 6 ) ), "N" )

   /* uniform */
   x := nd_Rand( n )
   Check( "Rand range", nd_Min( x ) >= 0 .AND. nd_Max( x ) < 1, .T. )
   Check( "Rand mean", Abs( nd_Mean( x ) - 0.5 ) < 0.005, .T. )
   Check( "Rand var", Abs( nd_Var( x ) - 1 / 12 ) < 0.002, .T. )
   x := nd_Uniform( 10, 20, n )
   Check( "Uniform range", nd_Min( x ) >= 10 .AND. nd_Max( x ) < 20, .T. )
   Check( "Uniform mean", Abs( nd_Mean( x ) - 15 ) < 0.05, .T. )

   /* integers */
   x := nd_RandInt( 1, 6, 60000 )
   Check( "RandInt range", nd_Min( x ) == 1 .AND. nd_Max( x ) == 6, .T. )
   Check( "RandInt integers", nd_All( nd_EQ( x, nd_Floor( x ) ) ), .T. )
   c := nd_Bincount( x )
   Check( "RandInt fair dice", nd_Max( nd_Abs( nd_Sub( nd_Slice( c, { 2, 7 } ), 10000 ) ) ) < 500, .T. )
   Check( "RandInt single value", nd_RandInt( 5, 5 ), 5 )
   Check( "RandInt low>high -> RTE", Err( {|| nd_RandInt( 6, 1 ) } ), 3012 )

   /* normal family */
   x := nd_Normal( 5, 2, n )
   Check( "Normal mean", Abs( nd_Mean( x ) - 5 ) < 0.03, .T. )
   Check( "Normal std", Abs( nd_Std( x ) - 2 ) < 0.03, .T. )
   x := nd_RandN( n )
   Check( "RandN within 1 std ~68.27%", Abs( nd_Mean( nd_LT( nd_Abs( x ), 1 ) ) - 0.6827 ) < 0.006, .T. )
   x := nd_LogNormal( 0, 0.5, n )
   Check( "LogNormal mean", Abs( nd_Mean( x ) - Exp( 0.125 ) ) < 0.01, .T. )

   /* other continuous */
   x := nd_Exponential( 3, n )
   Check( "Exponential mean", Abs( nd_Mean( x ) - 3 ) < 0.05, .T. )
   Check( "Exponential positive", nd_Min( x ) > 0, .T. )
   x := nd_Gamma( 2, 3, n )
   Check( "Gamma mean", Abs( nd_Mean( x ) - 6 ) < 0.1, .T. )
   Check( "Gamma var", Abs( nd_Var( x ) - 18 ) < 0.6, .T. )
   x := nd_Gamma( 0.5, 1, n )
   Check( "Gamma k<1 mean", Abs( nd_Mean( x ) - 0.5 ) < 0.02, .T. )
   x := nd_Beta( 2, 5, n )
   Check( "Beta mean", Abs( nd_Mean( x ) - 2 / 7 ) < 0.005, .T. )
   Check( "Beta range", nd_Min( x ) > 0 .AND. nd_Max( x ) < 1, .T. )
   x := nd_ChiSquare( 4, n )
   Check( "ChiSquare mean", Abs( nd_Mean( x ) - 4 ) < 0.06, .T. )

   /* discrete */
   x := nd_Poisson( 3, n )
   Check( "Poisson small mean", Abs( nd_Mean( x ) - 3 ) < 0.03, .T. )
   Check( "Poisson small var", Abs( nd_Var( x ) - 3 ) < 0.1, .T. )
   x := nd_Poisson( 50, n )
   Check( "Poisson big mean", Abs( nd_Mean( x ) - 50 ) < 0.15, .T. )
   Check( "Poisson big var", Abs( nd_Var( x ) - 50 ) < 1.5, .T. )
   Check( "Poisson integers", nd_All( nd_EQ( x, nd_Floor( x ) ) ) .AND. nd_Min( x ) >= 0, .T. )
   x := nd_Binomial( 10, 0.3, n )
   Check( "Binomial small mean", Abs( nd_Mean( x ) - 3 ) < 0.03, .T. )
   Check( "Binomial small var", Abs( nd_Var( x ) - 2.1 ) < 0.06, .T. )
   x := nd_Binomial( 1000, 0.4, n )
   Check( "Binomial big mean", Abs( nd_Mean( x ) - 400 ) < 0.5, .T. )
   Check( "Binomial big var", Abs( nd_Var( x ) - 240 ) < 5, .T. )
   Check( "Binomial range", nd_Min( x ) >= 0 .AND. nd_Max( x ) <= 1000 .AND. nd_All( nd_EQ( x, nd_Floor( x ) ) ), .T. )

   /* permutations, shuffle, choice */
   Check( "Permutation n", nd_ToString( nd_Sort( nd_Permutation( 10 ) ) ), nd_ToString( nd_Range( 1, 10 ) ) )
   a := nd_FromArray( { { 1, 10 }, { 2, 20 }, { 3, 30 }, { 4, 40 } } )
   b := nd_Permutation( a )
   Check( "Permutation keeps rows", nd_ToString( nd_Slice( b, NIL, 2 ) ), nd_ToString( nd_Mul( nd_Slice( b, NIL, 1 ), 10 ) ) )
   Check( "Permutation same rows", nd_ToString( nd_Sort( nd_Slice( b, NIL, 1 ) ) ), "[1, 2, 3, 4]" )
   Check( "Shuffle multiset", nd_ToString( nd_Sort( nd_Shuffle( nd_FromArray( { 5, 1, 5, 2 } ) ) ) ), "[1, 2, 5, 5]" )
   x := nd_Choice( nd_FromArray( { 10, 20, 30 } ), 3000 )
   Check( "Choice values", nd_ToString( nd_Unique( x ) ), "[10, 20, 30]" )
   Check( "Choice no replace", nd_ToString( nd_Sort( nd_Choice( 5, 5, .F. ) ) ), "[1, 2, 3, 4, 5]" )
   Check( "Choice no replace too many -> RTE", Err( {|| nd_Choice( 3, 4, .F. ) } ), 3012 )
   Check( "Choice probs certain", nd_ToString( nd_Unique( nd_Choice( nd_FromArray( { 10, 20, 30 } ), 100, NIL, nd_FromArray( { 0, 0, 1 } ) ) ) ), "[30]" )
   x := nd_Choice( 2, 40000, NIL, nd_FromArray( { 1, 3 } ) )
   Check( "Choice probs 1:3", Abs( nd_Mean( nd_EQ( x, 2 ) ) - 0.75 ) < 0.01, .T. )
   Check( "Choice weighted no replace", nd_ToString( nd_Sort( nd_Choice( 3, 2, .F., nd_FromArray( { 1, 1, 0 } ) ) ) ), "[1, 2]" )

   RETURN

STATIC PROCEDURE TestSortFast()
   LOCAL aCases := {}, x, a, s, i, n, lOk, nMed, aIdx, lStable
   LOCAL aSizes := { 0, 1, 2, 3, 15, 16, 17, 100, 1001, 20000 }

   FOR EACH n IN aSizes
      AAdd( aCases, { "random " + hb_ntos( n ), nd_Rand( n ) } )
      AAdd( aCases, { "sorted " + hb_ntos( n ), nd_Range( 1, n ) } )
      AAdd( aCases, { "reversed " + hb_ntos( n ), nd_Range( n, 1, -1 ) } )
      AAdd( aCases, { "equal " + hb_ntos( n ), nd_Ones( n ) } )
      AAdd( aCases, { "dups " + hb_ntos( n ), nd_RandInt( 1, 3, n ) } )
      AAdd( aCases, { "organ " + hb_ntos( n ), nd_Concat( nd_Range( 1, Int( n / 2 ) ), nd_Range( n - Int( n / 2 ), 1, -1 ) ) } )
   NEXT

   lOk := .T.
   lStable := .T.
   FOR EACH x IN aCases
      a := nd_ToArray( x[ 2 ] )
      IF Len( a ) != nd_Size( x[ 2 ] )   /* nd_Range(n,1,-1) etc. may differ for n=0 */
         LOOP
      ENDIF
      ASort( a )
      s := nd_ToArray( nd_Sort( x[ 2 ] ) )
      IF ! hb_ValToExp( s ) == hb_ValToExp( a )
         ? "  sort mismatch:", x[ 1 ]
         lOk := .F.
      ENDIF
      IF Len( a ) > 0
         nMed := iif( Len( a ) % 2 == 1, a[ Int( Len( a ) / 2 ) + 1 ], ( a[ Len( a ) / 2 ] + a[ Len( a ) / 2 + 1 ] ) / 2 )
         IF Abs( nd_Median( x[ 2 ] ) - nMed ) > 0.000000001
            ? "  median mismatch:", x[ 1 ]
            lOk := .F.
         ENDIF
         IF Abs( nd_Percentile( x[ 2 ], 30 ) - nd_Get( nd_Percentile( x[ 2 ], { 30, 1, 2, 3, 4, 5 } ), 1 ) ) > 0.000000001
            ? "  select vs sort percentile mismatch:", x[ 1 ]
            lOk := .F.
         ENDIF
      ENDIF
      /* argsort: sorted order and stability (equal values -> increasing positions) */
      aIdx := nd_ToArray( nd_ArgSort( x[ 2 ] ) )
      FOR i := 2 TO Len( aIdx )
         IF nd_Get( x[ 2 ], aIdx[ i - 1 ] ) > nd_Get( x[ 2 ], aIdx[ i ] ) .OR. ;
            ( nd_Get( x[ 2 ], aIdx[ i - 1 ] ) == nd_Get( x[ 2 ], aIdx[ i ] ) .AND. aIdx[ i - 1 ] > aIdx[ i ] )
            lStable := .F.
            ? "  argsort problem:", x[ 1 ]
            EXIT
         ENDIF
      NEXT
   NEXT
   Check( "Fast sort/median = reference (" + hb_ntos( Len( aCases ) ) + " cases)", lOk, .T. )
   Check( "ArgSort sorted & stable", lStable, .T. )

   x := nd_FromArray( { 3, 1, 2 } )
   x := nd_Concat( nd_Concat( nd_Div( nd_Zeros( 1 ), 0 ), x ), nd_Div( nd_Zeros( 1 ), 0 ) )   /* NaN,3,1,2,NaN */
   Check( "ArgSort NaN last, stable", nd_ToString( nd_ArgSort( x ) ), "[3, 4, 2, 1, 5]" )
   Check( "Percentile many with NaN", IsNaN( nd_Get( nd_Percentile( x, { 10, 50 } ), 2 ) ), .T. )

   RETURN

STATIC PROCEDURE TestNaN()
   LOCAL nan := nd_Get( nd_Div( nd_Zeros( 1 ), 0 ), 1 )
   LOCAL x := nd_FromArray( { 1, 2, 3, 4 } ), m, inf := nd_Get( nd_Div( nd_Ones( 1 ), 0 ), 1 )

   nd_Set( x, 2, nan )                          /* [1, nan, 3, 4] */
   Check( "IsNaN", nd_ToString( nd_IsNaN( x ) ), "[0, 1, 0, 0]" )
   Check( "IsNaN scalar", nd_IsNaN( nan ), .T. )
   Check( "IsInf", nd_ToString( nd_IsInf( nd_FromArray( { 1, 2 } ) ) ), "[0, 0]" )
   Check( "IsInf inf", nd_IsInf( inf ), .T. )
   Check( "IsFinite", nd_IsFinite( inf ) .OR. nd_IsFinite( nan ), .F. )
   Check( "Sum with NaN -> NaN", IsNaN( nd_Sum( x ) ), .T. )
   Check( "Min NaN first -> NaN", IsNaN( nd_Min( nd_FromArray( { 1, 2 } ) ) ), .F. )
   Check( "Min NaN later -> NaN", IsNaN( nd_Min( x ) ), .T. )
   Check( "NanSum", nd_NanSum( x ), 8 )
   Check( "NanMean", nd_NanMean( x ), 8 / 3 )
   Check( "NanMin", nd_NanMin( x ), 1 )
   Check( "NanMax", nd_NanMax( x ), 4 )
   Check( "NanArgMax original pos", nd_NanArgMax( x ), 4 )
   Check( "NanArgMin original pos", nd_NanArgMin( nd_FromArray( { 5, 1 } ) ), 2 )
   Check( "NanArgMin after NaN", nd_NanArgMin( nd_Concat( nd_Create( 1, nan ), nd_FromArray( { 5, 1 } ) ) ), 3 )
   Check( "NanVar ddof 1", nd_NanVar( x, NIL, 1 ), nd_Var( nd_FromArray( { 1, 3, 4 } ), NIL, 1 ) )
   Check( "NanStd", nd_NanStd( x ), nd_Std( nd_FromArray( { 1, 3, 4 } ) ) )
   Check( "NanMedian", nd_NanMedian( x ), 3 )
   Check( "NanPercentile", nd_NanPercentile( x, 50 ), 3 )
   Check( "NanQuantile many", nd_ToString( nd_NanQuantile( x, { 0, 1 } ) ), "[1, 4]" )
   Check( "NanCumSum", nd_ToString( nd_NanCumSum( x ) ), "[1, 1, 4, 8]" )
   Check( "NanCumProd", nd_ToString( nd_NanCumProd( x ) ), "[1, 1, 3, 12]" )
   Check( "CountValid", nd_CountValid( x ), 3 )
   Check( "NanToNum", nd_ToString( nd_NanToNum( x ) ), "[1, 0, 3, 4]" )
   Check( "NanToNum value", nd_ToString( nd_NanToNum( x, -1 ) ), "[1, -1, 3, 4]" )
   Check( "NanToNum inf", nd_ToString( nd_NanToNum( nd_Create( 2, inf ), 0, 99 ) ), "[99, 99]" )
   Check( "NanSum all NaN = 0", nd_NanSum( nd_Create( 3, nan ) ), 0 )
   Check( "NanMean all NaN = NIL", nd_NanMean( nd_Create( 3, nan ) ), NIL )
   m := nd_FromArray( { { 1, 2 }, { 3, 4 } } )
   nd_Set( m, 1, 2, nan )                       /* [[1, nan], [3, 4]] */
   Check( "NanMean axis 1", nd_ToString( nd_NanMean( m, 1 ) ), "[2, 4]" )
   Check( "NanMean axis 2", nd_ToString( nd_NanMean( m, 2 ) ), "[1, 3.5]" )
   Check( "NanMedian axis 1", nd_ToString( nd_NanMedian( m, 1 ) ), "[2, 4]" )
   Check( "CountValid axis 1", nd_ToString( nd_CountValid( m, 1 ) ), "[2, 1]" )

   RETURN

STATIC PROCEDURE TestIO()
   LOCAL cLF := Chr( 10 ), c, x, aHead, cFile, y, cOut

   c := "a,b,c" + cLF + "1,2,3" + cLF + "4,5,6" + cLF
   x := nd_FromText( c, ",", 1, NIL, NIL, @aHead )
   Check( "FromText", nd_ToString( x ), "[[1, 2, 3], [4, 5, 6]]" )
   Check( "FromText header", hb_ValToExp( aHead ), '{"a", "b", "c"}' )
   Check( "FromText usecols", nd_ToString( nd_FromText( c, ",", 1, { 1, -1 } ) ), "[[1, 3], [4, 6]]" )
   Check( "FromText CRLF", nd_ToString( nd_FromText( "1,2" + Chr( 13 ) + cLF + "3,4" ) ), "[[1, 2], [3, 4]]" )
   Check( "FromText comment/blank", nd_ToString( nd_FromText( "# x" + cLF + cLF + "1;2" + cLF + "  " + cLF + "3;4", ";" ) ), "[[1, 2], [3, 4]]" )
   Check( "FromText decimal comma", nd_ToString( nd_FromText( "1,5;2,25" + cLF + "-3;4", ";", 0, NIL, "," ) ), "[[1.5, 2.25], [-3, 4]]" )
   Check( "FromText whitespace", nd_ToString( nd_FromText( "  1   2" + Chr( 9 ) + "3" + cLF + "4 5 6", " " ) ), "[[1, 2, 3], [4, 5, 6]]" )
   Check( "FromText quotes", nd_ToString( nd_FromText( '"1","2"' + cLF + '" 3 ",4' ) ), "[[1, 2], [3, 4]]" )
   Check( "FromText quoted header", ( nd_FromText( '"x,1","say ""hi"""' + cLF + "1,2", ",", 1, NIL, NIL, @aHead ), aHead[ 1 ] + "|" + aHead[ 2 ] ), 'x,1|say "hi"' )
   x := nd_FromText( "1,,3" + cLF + "x,5,6" )
   Check( "FromText missing -> NaN", nd_ToString( nd_IsNaN( x ) ), "[[0, 1, 0], [1, 0, 0]]" )
   Check( "FromText + NanMean", nd_ToString( nd_NanMean( x, 1 ) ), "[1, 5, 4.5]" )
   Check( "FromText E notation", nd_Get( nd_FromText( "4.33E-36" ), 1, 1 ) * 10 ^ 36, 4.33 )
   Check( "FromText nan/inf", nd_ToString( nd_IsFinite( nd_FromText( "nan,inf,-Inf,1" ) ) ), "[[0, 0, 0, 1]]" )
   Check( "FromText BOM", nd_ToString( nd_FromText( Chr( 0xEF ) + Chr( 0xBB ) + Chr( 0xBF ) + "7,8" ) ), "[[7, 8]]" )
   Check( "FromText ragged -> RTE", Err( {|| nd_FromText( "1,2" + cLF + "3" ) } ), 3012 )
   Check( "FromText bad col -> RTE", Err( {|| nd_FromText( "1,2", ",", 0, { 3 } ) } ), 1132 )
   Check( "FromText empty", hb_ValToExp( nd_Shape( nd_FromText( "" ) ) ), "{0, 0}" )

   /* writing */
   Check( "ToText", nd_ToText( nd_FromArray( { { 1, 2.5 }, { -3, 0.1 } } ) ), "1,2.5" + cLF + "-3,0.1" + cLF )
   Check( "ToText 1D column", nd_ToText( nd_FromArray( { 1, 2 } ) ), "1" + cLF + "2" + cLF )
   Check( "ToText header+decimal comma", nd_ToText( nd_FromArray( { { 1.5, 2 } } ), ";", ",", { "a", "b;c" } ), 'a;"b;c"' + cLF + "1,5;2" + cLF )
   Check( "ToText nan/inf", nd_ToText( nd_FromArray( { nan_(), nd_Get( nd_Div( nd_Ones( 1 ), 0 ), 1 ) } ) ), "nan" + cLF + "inf" + cLF )

   Check( "ToText fast formats", StrTran( nd_ToText( nd_FromArray( { 0.05, -0.5, 100, 1234567.125, 0.1 + 0.2, -7 } ) ), cLF, " " ), "0.05 -0.5 100 1234567.125 0.30000000000000004 -7 " )
   Check( "ToText tiny/huge", StrTran( nd_ToText( nd_FromText( "4.33E-36,1e300" ) ), cLF, " " ), "4.33e-36,1e+300 " )
   Check( "FromText fast parse", nd_ToString( nd_FromText( "1e5,-.5,5.,0.000001,+2,1E-3" ) ), "[[100000, -0.5, 5, 1e-06, 2, 0.001]]" )
   Check( "FromText not number", nd_ToString( nd_IsNaN( nd_FromText( "1e,.,-,1.2.3,0x10" ) ) ), "[[1, 1, 1, 1, 1]]" )
   Check( "FromText 17 digits", nd_Get( nd_FromText( "0.30000000000000004" ), 1, 1 ) == 0.1 + 0.2, .T. )

   y := nd_Mul( nd_RandN( 200000 ), 1000 )
   Check( "ToText/FromText 200000 exact", nd_All( nd_EQ( nd_Reshape( nd_FromText( nd_ToText( y ) ), -1 ), y ) ), .T. )
   y := nd_Round( y, 2 )
   Check( "ToText/FromText rounded exact", nd_All( nd_EQ( nd_Reshape( nd_FromText( nd_ToText( y ) ), -1 ), y ) ), .T. )

   /* exact round trip through file */
   y := nd_Div( nd_RandN( { 50, 4 } ), nd_FromArray( { 1, 3, 7, 1000000 } ) )
   nd_Set( y, 2, 2, nan_() )
   cFile := hb_DirTemp() + "hbnumpy_test.csv"
   Check( "SaveTxt", nd_SaveTxt( cFile, y, ";", ",", { "a", "b", "c", "d" } ), .T. )
   x := nd_LoadTxt( cFile, ";", 1, NIL, ",", @aHead )
   Check( "LoadTxt header", Len( aHead ), 4 )
   Check( "LoadTxt shape", hb_ValToExp( nd_Shape( x ) ), "{50, 4}" )
   cOut := nd_ToText( nd_NanToNum( nd_Sub( x, y ) ) )
   Check( "SaveTxt/LoadTxt exact round trip", nd_Max( nd_Abs( nd_NanToNum( nd_Sub( x, y ) ) ) ), 0 )
   Check( "LoadTxt keeps NaN", nd_IsNaN( nd_Get( x, 2, 2 ) ), .T. )
   FErase( cFile )
   Check( "LoadTxt missing file -> NIL", nd_LoadTxt( cFile ), NIL )
   HB_SYMBOL_UNUSED( cOut )

   RETURN

STATIC FUNCTION nan_()
   RETURN nd_Get( nd_Div( nd_Zeros( 1 ), 0 ), 1 )

STATIC PROCEDURE TestFFT()
   LOCAL n, x, xi, r, d, k, lOk, lInv, lRfft, a, m, b, t, f
   LOCAL PI := 3.14159265358979323846

   r := nd_FFT( nd_FromArray( { 1, 2, 3, 4 } ) )
   Check( "FFT re", nd_ToString( r[ 1 ] ), "[10, -2, -2, -2]" )
   Check( "FFT im", nd_ToString( r[ 2 ] ), "[0, 2, 0, -2]" )

   /* compare with DFT by definition for many lengths (power of 2 and Bluestein) */
   lOk := lInv := lRfft := .T.
   FOR EACH n IN { 1, 2, 3, 5, 7, 8, 12, 16, 31, 100, 127 }
      x := nd_RandN( n )
      xi := nd_RandN( n )
      k := nd_Range( 0, n - 1 )
      a := nd_Mul( nd_Outer( k, k ), 2 * PI / n )        /* angles k*j*2pi/n */
      d := { nd_Add( nd_MatMul( nd_Cos( a ), x ), nd_MatMul( nd_Sin( a ), xi ) ), ;
             nd_Sub( nd_MatMul( nd_Cos( a ), xi ), nd_MatMul( nd_Sin( a ), x ) ) }
      r := nd_FFT( x, xi )
      IF ! NearTol( r[ 1 ], d[ 1 ], 0.0000001 ) .OR. ! NearTol( r[ 2 ], d[ 2 ], 0.0000001 )
         ? "  FFT mismatch n =", n
         lOk := .F.
      ENDIF
      r := nd_IFFT( r[ 1 ], r[ 2 ] )
      IF ! Near( r[ 1 ], x ) .OR. ! Near( r[ 2 ], xi )
         ? "  IFFT mismatch n =", n
         lInv := .F.
      ENDIF
      r := nd_RFFT( x )
      b := nd_FFT( x )
      IF nd_Size( r[ 1 ] ) != Int( n / 2 ) + 1 .OR. ;
         ! Near( r[ 1 ], nd_Slice( b[ 1 ], { 1, Int( n / 2 ) + 1 } ) ) .OR. ;
         ! Near( nd_IRFFT( r[ 1 ], r[ 2 ], n ), x )
         ? "  RFFT mismatch n =", n
         lRfft := .F.
      ENDIF
   NEXT
   Check( "FFT = DFT definition (11 lengths)", lOk, .T. )
   Check( "IFFT(FFT(x)) = x", lInv, .T. )
   Check( "RFFT/IRFFT", lRfft, .T. )
   Check( "IRFFT default length", nd_Size( nd_IRFFT( nd_Zeros( 5 ), nd_Zeros( 5 ) ) ), 8 )

   Check( "FFT n padding", nd_ToString( nd_FFT( nd_FromArray( { 1, 1 } ), NIL, 4 )[ 1 ] ), "[2, 1, 0, 1]" )
   m := nd_RandN( { 4, 6 } )
   r := nd_FFT( m, NIL, NIL, 1 )
   b := nd_FFT( nd_Transpose( m ) )
   Check( "FFT axis 1", Near( r[ 1 ], nd_Transpose( b[ 1 ] ) ) .AND. Near( r[ 2 ], nd_Transpose( b[ 2 ] ) ), .T. )
   r := nd_FFT2( m )
   b := nd_FFT( m )
   b := nd_FFT( b[ 1 ], b[ 2 ], NIL, 1 )
   Check( "FFT2", Near( r[ 1 ], b[ 1 ] ) .AND. Near( r[ 2 ], b[ 2 ] ), .T. )
   r := nd_IFFT2( r[ 1 ], r[ 2 ] )
   Check( "IFFT2", Near( r[ 1 ], m ), .T. )

   Check( "FFTFreq 8", nd_ToString( nd_FFTFreq( 8 ) ), "[0, 0.125, 0.25, 0.375, -0.5, -0.375, -0.25, -0.125]" )
   Check( "FFTFreq 5 d", nd_ToString( nd_FFTFreq( 5, 0.1 ) ), "[0, 2, 4, -4, -2]" )
   Check( "RFFTFreq 8", nd_ToString( nd_RFFTFreq( 8 ) ), "[0, 0.125, 0.25, 0.375, 0.5]" )
   Check( "FFTShift odd", nd_ToString( nd_FFTShift( nd_Range( 0, 4 ) ) ), "[3, 4, 0, 1, 2]" )
   Check( "FFTShift even", nd_ToString( nd_FFTShift( nd_Range( 0, 5 ) ) ), "[3, 4, 5, 0, 1, 2]" )
   Check( "IFFTShift", nd_ToString( nd_IFFTShift( nd_FFTShift( nd_Range( 0, 4 ) ) ) ), "[0, 1, 2, 3, 4]" )
   Check( "FFTShift 2D", nd_ToString( nd_FFTShift( nd_FromArray( { { 1, 2 }, { 3, 4 } } ) ) ), "[[4, 3], [2, 1]]" )

   /* 5 Hz + 12 Hz signal sampled at 100 Hz for 1 second */
   t := nd_Div( nd_Range( 0, 99 ), 100 )
   x := nd_Add( nd_Sin( nd_Mul( t, 2 * PI * 5 ) ), nd_Mul( nd_Sin( nd_Mul( t, 2 * PI * 12 ) ), 0.5 ) )
   r := nd_RFFT( x )
   f := nd_RFFTFreq( 100, 0.01 )
   a := nd_CAbs( r[ 1 ], r[ 2 ] )
   Check( "Spectrum main peak 5 Hz", nd_Get( f, nd_ArgMax( a ) ), 5 )
   Check( "Spectrum amplitudes", Round( nd_Get( a, 6 ), 6 ) == 50 .AND. Round( nd_Get( a, 13 ), 6 ) == 25, .T. )
   Check( "Parseval", Abs( nd_Sum( nd_Square( x ) ) - nd_Sum( nd_Square( nd_CAbs( nd_FFT( x )[ 1 ], nd_FFT( x )[ 2 ] ) ) ) / 100 ) < 0.000001, .T. )
   Check( "Angle", nd_ToString( nd_Angle( nd_FromArray( { 1, 0, -1 } ), nd_FromArray( { 0, 1, 0 } ) ) ), ;
          nd_ToString( nd_FromArray( { 0, PI / 2, PI } ) ) )

   /* convolution / correlation */
   a := nd_FromArray( { 1, 2, 3 } )
   b := nd_FromArray( { 0, 1, 0.5 } )
   Check( "Convolve full", nd_ToString( nd_Convolve( a, b ) ), "[0, 1, 2.5, 4, 1.5]" )
   Check( "Convolve same", nd_ToString( nd_Convolve( a, b, "same" ) ), "[1, 2.5, 4]" )
   Check( "Convolve valid", nd_ToString( nd_Convolve( a, b, "valid" ) ), "[2.5]" )
   Check( "Correlate", nd_ToString( nd_Correlate( a, b ) ), "[3.5]" )
   Check( "Correlate full", nd_ToString( nd_Correlate( a, b, "full" ) ), "[0.5, 2, 3.5, 3, 0]" )
   a := nd_RandN( 300 )
   b := nd_RandN( 200 )
   Check( "Convolve FFT path = direct", NearTol( nd_Convolve( a, b ), nd_PolyMul( a, b ), 0.000000001 ), .T. )
   Check( "Convolve bad mode -> RTE", Err( {|| nd_Convolve( a, b, "xyz" ) } ), 3012 )

   RETURN

STATIC PROCEDURE TestEig()
   LOCAL r, a, n, lOk := .T., s

   r := nd_EigVals( nd_FromArray( { { 0, -1 }, { 1, 0 } } ) )   /* rotation: +-i */
   Check( "Eig rotation re", nd_ToString( r[ 1 ] ), "[0, 0]" )
   Check( "Eig rotation im", nd_ToString( nd_Sort( r[ 2 ] ) ), "[-1, 1]" )
   r := nd_EigVals( nd_FromArray( { { 2, 0, 0 }, { 0, 3, 4 }, { 0, 4, 9 } } ) )
   Check( "Eig symmetric = EigH", Near( nd_Sort( r[ 1 ] ), nd_EigValsH( nd_FromArray( { { 2, 0, 0 }, { 0, 3, 4 }, { 0, 4, 9 } } ) ) ), .T. )
   Check( "Eig symmetric real", nd_All( nd_EQ( r[ 2 ], 0 ) ), .T. )
   r := nd_EigVals( nd_FromArray( { { 2, 1 }, { 0, 2 } } ) )
   Check( "Eig defective", nd_ToString( r[ 1 ] ), "[2, 2]" )

   FOR EACH n IN { 1, 2, 3, 6, 10, 30, 60 }
      a := nd_RandN( { n, n } )
      r := nd_Eig( a )
      /* A @ (Vr + i Vi) = (Vr + i Vi) * (wr + i wi) */
      IF ! NearTol( nd_MatMul( a, r[ 3 ] ), nd_Sub( nd_Mul( r[ 3 ], r[ 1 ] ), nd_Mul( r[ 4 ], r[ 2 ] ) ), 0.00000001 ) .OR. ;
         ! NearTol( nd_MatMul( a, r[ 4 ] ), nd_Add( nd_Mul( r[ 3 ], r[ 2 ] ), nd_Mul( r[ 4 ], r[ 1 ] ) ), 0.00000001 )
         ? "  Eig A@V != V*w for n =", n
         lOk := .F.
      ENDIF
      s := nd_Add( nd_Sum( nd_Square( r[ 3 ] ), 1 ), nd_Sum( nd_Square( r[ 4 ] ), 1 ) )
      IF ! Near( s, nd_Ones( n ) )
         ? "  Eig vectors not unit length, n =", n
         lOk := .F.
      ENDIF
      IF Abs( nd_Sum( r[ 1 ] ) - nd_Trace( a ) ) > 0.00000001 .OR. Abs( nd_Sum( r[ 2 ] ) ) > 0.00000001
         ? "  Eig sum != trace, n =", n
         lOk := .F.
      ENDIF
   NEXT
   Check( "Eig random 1..60: A@V=V*w, |v|=1, sum=trace", lOk, .T. )
   Check( "Eig not square -> RTE", Err( {|| nd_Eig( nd_Zeros( { 2, 3 } ) ) } ), 3012 )
   Check( "Eig NaN -> RTE", Err( {|| nd_Eig( nd_Div( nd_Zeros( { 2, 2 } ), 0 ) ) } ), 3012 )

   /* polynomials */
   Check( "PolyVal", nd_PolyVal( { 1, 2, 3 }, 2 ), 11 )
   Check( "PolyVal ND", nd_ToString( nd_PolyVal( nd_FromArray( { 1, 0, -1 } ), nd_FromArray( { 0, 1, 2 } ) ) ), "[-1, 0, 3]" )
   a := nd_Range( 0, 9 )
   Check( "PolyFit exact", Near( nd_PolyFit( a, nd_PolyVal( { 2, -3, 1 }, a ), 2 ), nd_FromArray( { 2, -3, 1 } ) ), .T. )
   Check( "PolyFit line", Near( nd_PolyFit( nd_FromArray( { 0, 1, 2, 3 } ), nd_FromArray( { 1, 3, 5, 7.4 } ), 1 ), nd_FromArray( { 2.12, 0.92 } ) ), .T. )
   r := nd_Roots( { 1, -3, 2 } )
   Check( "Roots real", nd_ToString( nd_Sort( r[ 1 ] ) ), "[1, 2]" )
   r := nd_Roots( { 1, 0, 1 } )
   Check( "Roots complex", nd_ToString( nd_Sort( r[ 2 ] ) ) + nd_ToString( r[ 1 ] ), "[-1, 1][0, 0]" )
   r := nd_Roots( { 1, -6, 11, -6 } )
   Check( "Roots cubic", Near( nd_Sort( r[ 1 ] ), nd_FromArray( { 1, 2, 3 } ) ), .T. )
   r := nd_Roots( { 0, 1, -1, 0 } )
   Check( "Roots leading/trailing zeros", nd_ToString( nd_Sort( r[ 1 ] ) ), "[0, 1]" )
   Check( "PolyDer", nd_ToString( nd_PolyDer( { 1, 2, 3 } ) ), "[2, 2]" )
   Check( "PolyDer 2", nd_ToString( nd_PolyDer( { 3, 2, 1 }, 2 ) ), "[6]" )
   Check( "PolyInt", nd_ToString( nd_PolyInt( { 3, 2, 1 } ) ), "[1, 1, 1, 0]" )
   Check( "PolyInt k", nd_ToString( nd_PolyInt( { 3, 2, 1 }, 1, 5 ) ), "[1, 1, 1, 5]" )
   Check( "PolyAdd", nd_ToString( nd_PolyAdd( { 1, 2 }, { 1, 1, 1 } ) ), "[1, 2, 3]" )
   Check( "PolySub", nd_ToString( nd_PolySub( { 1, 2 }, { 1, 1, 1 } ) ), "[-1, 0, 1]" )
   Check( "PolyMul", nd_ToString( nd_PolyMul( { 1, 1 }, { 1, -1 } ) ), "[1, 0, -1]" )
   r := nd_PolyDiv( { 1, 2, 3 }, { 1, 1 } )
   Check( "PolyDiv", nd_ToString( r[ 1 ] ) + nd_ToString( r[ 2 ] ), "[1, 1][2]" )
   r := nd_PolyDiv( { 1, 0, -1 }, { 1, 1 } )
   Check( "PolyDiv exact", nd_ToString( r[ 1 ] ) + nd_ToString( r[ 2 ] ), "[1, -1][0]" )

   RETURN

STATIC FUNCTION NearTol( a, b, nTol )
   RETURN hb_ValToExp( nd_Shape( a ) ) == hb_ValToExp( nd_Shape( b ) ) .AND. ;
          ( nd_Size( a ) == 0 .OR. nd_Max( nd_Abs( nd_Sub( a, b ) ) ) < nTol * Max( 1, nd_Max( nd_Abs( b ) ) ) )

STATIC PROCEDURE TestClass()
   LOCAL o := NDArray( { { 1, 2 }, { 3, 4 } } ), v, c, r

   Check( "Class ValType", ValType( o ), "O" )
   Check( "Class Shape", hb_ValToExp( o:Shape ), "{2, 2}" )
   Check( "Class Sum", o:Sum(), 10 )
   Check( "Class Sum axis -> object", o:Sum( 1 ):ToString(), "[4, 6]" )
   Check( "Class +", ( o + 1 ):ToString(), "[[2, 3], [4, 5]]" )
   Check( "Class * object", ( o * o ):ToString(), "[[1, 4], [9, 16]]" )
   Check( "Class - broadcast", ( o - NDArray( { 1, 2 } ) ):ToString(), "[[0, 0], [2, 2]]" )
   Check( "Class /", ( o / 2 ):ToString(), "[[0.5, 1], [1.5, 2]]" )
   Check( "Class ^", ( o ^ 2 ):Sum(), 30 )
   Check( "Class %", ( o % 2 ):ToString(), "[[1, 0], [1, 0]]" )
   Check( "Class >", ( o > 2 ):ToString(), "[[0, 0], [1, 1]]" )
   Check( "Class <=", ( o <= 2 ):CountNonZero(), 2 )
   Check( "Class EQ method", o:EQ( 4 ):ToString(), "[[0, 0], [0, 1]]" )
   Check( "Class == NIL", o == NIL, .F. )
   Check( "Class T", o:T:ToString(), "[[1, 3], [2, 4]]" )
   Check( "Class MatMul", o:MatMul( o ):ToString(), "[[7, 10], [15, 22]]" )
   Check( "Class Inv", Near( o:MatMul( o:Inv() ):pND, nd_Eye( 2 ) ), .T. )
   Check( "Class chain", NDArray( { 3, 1, 2 } ):Sort():CumSum():ToString(), "[1, 3, 6]" )
   Check( "Class row", o[ 1 ]:ToString(), "[1, 2]" )
   Check( "Class element", o[ 2 ][ 1 ], 3 )
   Check( "Class negative index", o[ -1 ]:ToString(), "[3, 4]" )
   v := NDArray( { 1, 2, 3 } )
   v[ 2 ] := 9
   Check( "Class assign", v:ToString(), "[1, 9, 3]" )
   o:Set( 1, 2, 7 )
   Check( "Class Set", o:ToString(), "[[1, 7], [3, 4]]" )
   c := NDArray( o )
   c[ 1 ] := 0
   Check( "Class copy independent", o:Sum() == 15 .AND. c:Sum() == 7, .T. )
   r := o:Eig()
   Check( "Class array result wrapped", ValType( r[ 1 ] ) + ValType( r[ 3 ] ), "OO" )
   r := NDArray( { 1, 2, 3, 4 } ):FFT()
   Check( "Class FFT", r[ 1 ]:ToString(), "[10, -2, -2, -2]" )
   Check( "Class nd_* accepts object", nd_Sum( o ) + nd_Get( nd_Add( o, v:Take( { 1, 1 } ) ), 1, 1 ), 17 )
   Check( "Class nd_IsND object", nd_IsND( o ), .T. )
   Check( "Class from pointer", NDArray( nd_Zeros( 3 ) ):Size(), 3 )
   Check( "Class from number", NDArray( 5 ):ToString(), "[5]" )
   Check( "Class NaN funcs", NDArray( { 1, 3 } ):NanMean(), 2 )
   Check( "Class unknown method -> RTE", Err( {|| o:NoSuchFunc() } ), 1004 )
   Check( "Class bad ctor -> RTE", Err( {|| NDArray( "x" ) } ), 3012 )

   RETURN

STATIC FUNCTION IsNaN( n )
   RETURN ValType( n ) == "N" .AND. nd_Any( nd_NE( nd_Create( 1, n ), n ) )

/* max abs difference below tolerance, shapes must match */
STATIC FUNCTION Near( a, b )
   IF ! hb_ValToExp( nd_Shape( a ) ) == hb_ValToExp( nd_Shape( b ) )
      RETURN .F.
   ENDIF
   RETURN nd_Max( nd_Abs( nd_Sub( a, b ) ) ) < 0.000000001

STATIC FUNCTION Err( bCode )
   LOCAL nSub := 0
   BEGIN SEQUENCE WITH {| e | Break( e ) }
      Eval( bCode )
   RECOVER USING nSub
      nSub := nSub:subCode
   END SEQUENCE
   RETURN nSub

STATIC PROCEDURE Check( cName, xGot, xExp )
   IF ValType( xGot ) == ValType( xExp ) .AND. ;
      iif( ValType( xGot ) == "N", Abs( xGot - xExp ) < 0.0000001, xGot == xExp )
      s_nPass++
   ELSE
      s_nFail++
      ? "FAIL:", cName, "got:", hb_ValToExp( xGot ), "expected:", hb_ValToExp( xExp )
   ENDIF
   RETURN
