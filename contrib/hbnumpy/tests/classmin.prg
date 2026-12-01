/* Minimal program using only TNDArray methods: checks that all nd_*()
 * functions are linked and callable by name (see tndarray.prg) */

#require "hbnumpy"

PROCEDURE Main()

   LOCAL o := NDArray( { 1, 2, 3, 4 } )
   LOCAL lOk := ;
      o:FFT()[ 1 ]:ToString() == "[10, -2, -2, -2]" .AND. ;
      NDArray( { { 2, 0 }, { 0, 3 } } ):EigVals()[ 1 ]:Sum() == 5 .AND. ;
      o:Median() == 2.5 .AND. o:Permutation():Size() == 4 .AND. ;
      o:ToText() == "1" + Chr( 10 ) + "2" + Chr( 10 ) + "3" + Chr( 10 ) + "4" + Chr( 10 ) .AND. ;
      o:NanStd() > 0 .AND. o:Convolve( o ):Size() == 7

   ? iif( lOk, "classmin: OK", "classmin: FAILED" )
   ErrorLevel( iif( lOk, 0, 1 ) )

   RETURN
