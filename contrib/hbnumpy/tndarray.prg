/*
 * hbnumpy - TNDArray class: object interface to ND arrays
 *
 * Copyright 2026 Srdjan Dragojlovic
 *
 * This program is free software; you can redistribute it and/or modify
 * it under the terms of the GNU General Public License as published by
 * the Free Software Foundation; either version 2, or (at your option)
 * any later version.
 *
 * This program is distributed in the hope that it will be useful,
 * but WITHOUT ANY WARRANTY; without even the implied warranty of
 * MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
 * GNU General Public License for more details.
 *
 * You should have received a copy of the GNU General Public License
 * along with this program; see the file LICENSE.txt.  If not, write to
 * the Free Software Foundation, Inc., 51 Franklin Street, Fifth Floor,
 * Boston, MA 02110-1301 USA (or visit https://www.gnu.org/licenses/).
 *
 * As a special exception, the Harbour Project gives permission for
 * additional uses of the text contained in its release of Harbour.
 *
 * The exception is that, if you link the Harbour libraries with other
 * files to produce an executable, this does not by itself cause the
 * resulting executable to be covered by the GNU General Public License.
 * Your use of that executable is in no way restricted on account of
 * linking the Harbour library code into it.
 *
 * This exception does not however invalidate any other reasons why
 * the executable file might be covered by the GNU General Public License.
 *
 * This exception applies only to the code released by the Harbour
 * Project under the name Harbour.  If you copy code from other
 * Harbour Project or Free Software Foundation releases into a copy of
 * Harbour, as the General Public License permits, the exception does
 * not apply to the code that you add in this way.  To avoid misleading
 * anyone as to the status of such modified files, you must delete
 * this exception notice from them.
 *
 * If you write modifications of your own for Harbour, it is your choice
 * whether to permit this exception to apply to your modifications.
 * If you do not wish that, delete this exception notice.
 *
 */

/*
 * o := NDArray( { { 1, 2 }, { 3, 4 } } )
 *
 *    o:Sum(), o:Mean( 1 ), o:Reshape( { 4 } ), o:Inv(), o:FFT() ...
 *       every nd_<Name>( <pND>, ... ) function is available as method
 *       o:<Name>( ... ); ND results are returned as TNDArray objects
 *       (also inside returned arrays, e.g. o:Eig()[ 3 ])
 *    o:T                       transposed copy
 *    o:pND                     underlying ND pointer
 *    o + x, o - x, o * x, o / x, o % x, o ^ x      element-wise
 *    o < x, o <= x, o > x, o >= x                  element-wise 0/1
 *       x: number, ND pointer or TNDArray (NumPy broadcasting)
 *    o[ i ]                    element (1D) or sub-array (row)
 *    o[ i ] := x               set element / row
 *
 * Notes:
 *    - number on the left (2 * o) and unary minus (-o) are not supported
 *      by Harbour operator overloading: use o * 2 and o:Negative()
 *    - == and != are not overloaded (IF o == NIL must keep working),
 *      use o:EQ( x ), o:NE( x ) for element-wise comparison
 *    - o[ i ][ j ] := x does not change o (o[ i ] is a copy), use
 *      o:Set( i, j, x )
 *    - all nd_*() functions accept TNDArray objects in place of ND pointers
 */

#include "hbclass.ch"
#include "error.ch"

/* methods are called by name (hb_IsFunction()/hb_ExecFromArray()),
 * so all nd_*() functions must be linked and registered as symbols:
 * the library module built from hbnumpy.hbx requests all of them */
REQUEST __HBEXTERN__HBNUMPY__

FUNCTION NDArray( xValue )
   RETURN TNDArray():New( xValue )

CREATE CLASS TNDArray

   VAR pND READONLY

   METHOD New( xValue )

   ACCESS T INLINE TNDArray():New( nd_Transpose( ::pND ) )

   OPERATOR "+"  ARG x INLINE TNDArray():New( nd_Add( ::pND, x ) )
   OPERATOR "-"  ARG x INLINE TNDArray():New( nd_Sub( ::pND, x ) )
   OPERATOR "*"  ARG x INLINE TNDArray():New( nd_Mul( ::pND, x ) )
   OPERATOR "/"  ARG x INLINE TNDArray():New( nd_Div( ::pND, x ) )
   OPERATOR "%"  ARG x INLINE TNDArray():New( nd_Mod( ::pND, x ) )
   OPERATOR "^"  ARG x INLINE TNDArray():New( nd_Power( ::pND, x ) )
   OPERATOR "<"  ARG x INLINE TNDArray():New( nd_LT( ::pND, x ) )
   OPERATOR "<=" ARG x INLINE TNDArray():New( nd_LE( ::pND, x ) )
   OPERATOR ">"  ARG x INLINE TNDArray():New( nd_GT( ::pND, x ) )
   OPERATOR ">=" ARG x INLINE TNDArray():New( nd_GE( ::pND, x ) )

   METHOD Index( nIndex, xValue ) OPERATOR "[]"

   ERROR HANDLER CallND

ENDCLASS

METHOD New( xValue ) CLASS TNDArray

   DO CASE
   CASE ValType( xValue ) == "P"
      IF ! nd_IsND( xValue )
         RETURN NDArrayError( "invalid ND pointer", xValue )
      ENDIF
      ::pND := xValue                       /* wrap, no copy */
   CASE ValType( xValue ) == "O"
      IF ! nd_IsND( xValue )
         RETURN NDArrayError( "not an ND array object", xValue )
      ENDIF
      ::pND := nd_Copy( xValue )            /* like numpy.array( a ) */
   CASE ValType( xValue ) == "A"
      ::pND := nd_FromArray( xValue )
   CASE ValType( xValue ) == "N"
      ::pND := nd_FromArray( { xValue } )
   CASE xValue == NIL
      ::pND := nd_Zeros( 0 )
   OTHERWISE
      RETURN NDArrayError( "invalid argument", xValue )
   ENDCASE

   RETURN Self

/* o[ i ] -> element or sub-array, o[ i ] := x */
METHOD Index( nIndex, xValue ) CLASS TNDArray

   IF PCount() > 1
      nd_Set( ::pND, nIndex, xValue )
      RETURN xValue
   ENDIF

   RETURN ndWrap( nd_Get( ::pND, nIndex ) )

/* o:<Name>( ... ) -> nd_<Name>( o, ... ) */
METHOD CallND( ... ) CLASS TNDArray

   LOCAL cMsg := __GetMessage()
   LOCAL cFunc := "ND_" + cMsg
   LOCAL aArgs

   IF ! hb_LeftEq( cMsg, "_" ) .AND. hb_IsFunction( cFunc )
      aArgs := hb_AParams()
      hb_AIns( aArgs, 1, ::pND, .T. )
      RETURN ndWrap( hb_ExecFromArray( cFunc, aArgs ) )
   ENDIF

   RETURN NDArrayError( "no method " + cMsg, Self, EG_NOMETHOD, 1004, cMsg )

STATIC FUNCTION ndWrap( xValue )

   LOCAL x

   IF ValType( xValue ) == "P" .AND. nd_IsND( xValue )
      RETURN TNDArray():New( xValue )
   ELSEIF ValType( xValue ) == "A"
      FOR EACH x IN xValue
         IF ValType( x ) == "P" .AND. nd_IsND( x )
            x := TNDArray():New( x )
         ENDIF
      NEXT
   ENDIF

   RETURN xValue

STATIC FUNCTION NDArrayError( cDesc, xArg, nGen, nSub, cOper )

   LOCAL oErr := ErrorNew()

   oErr:severity    := ES_ERROR
   oErr:genCode     := hb_defaultValue( nGen, EG_ARG )
   oErr:subSystem   := "HBNUMPY"
   oErr:subCode     := hb_defaultValue( nSub, 3012 )
   oErr:description := cDesc
   oErr:operation   := "TNDArray" + iif( HB_ISSTRING( cOper ), ":" + cOper, "" )
   oErr:args        := { xArg }

   RETURN Eval( ErrorBlock(), oErr )
