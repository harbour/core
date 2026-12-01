/*
 * hbnumpy - fast numeric (double) arrays stored in C memory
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
 * hbnumpy core: N-dimensional arrays of doubles stored in C memory.
 *
 * An ND array is a GC collectable pointer item holding a contiguous,
 * row-major (C order) buffer of doubles plus its shape. It is released
 * automatically by HVM when no longer referenced.
 *
 * Differences from NumPy (by design):
 *   - indexes are 1-based like Harbour arrays, negative index counts from
 *     the end (-1 = last), slice ranges are inclusive like FOR..NEXT
 *   - axes are 1-based (nAxis = 1 means rows dimension of a matrix)
 *   - every operation returns a new array (no views), only nd_Set() and
 *     nd_Fill() modify an array in place
 *   - only one data type: double
 *
 * Plain C loops over contiguous memory - compilers auto-vectorize them
 * (SSE/AVX on x86, NEON on ARM) at -O2/-O3, no external dependencies.
 */

#include <math.h>
#include <string.h>
#include <stdlib.h>
#include <stdio.h>

#include "hbapi.h"
#include "hbapiitm.h"
#include "hbapierr.h"
#include "hbapicls.h"
#include "hbapilng.h"

#include "hbndarr.h"

/* NaN computed at runtime (constant 0.0/0.0 is rejected by some compilers) */
double hb_nd_nan( void )
{
   volatile double d = 0.0;
   return d / d;
}

static HB_GARBAGE_FUNC( hb_nd_destructor )
{
   PHB_NDARRAY * ppArr = ( PHB_NDARRAY * ) Cargo;

   if( *ppArr )
   {
      if( ( *ppArr )->pData )
         hb_xfree( ( *ppArr )->pData );
      hb_xfree( *ppArr );
      *ppArr = NULL;
   }
}

static const HB_GC_FUNCS s_gcNDFuncs =
{
   hb_nd_destructor,
   hb_gcDummyMark
};

/* ------------------------------------------------------------------ */
/* helpers                                                             */
/* ------------------------------------------------------------------ */

void hb_nd_errArg( void )
{
   hb_errRT_BASE_SubstR( EG_ARG, 3012, NULL, HB_ERR_FUNCNAME, HB_ERR_ARGS_BASEPARAMS );
}

void hb_nd_errShape( void )
{
   hb_errRT_BASE_SubstR( EG_ARG, 3012, "shapes are not compatible", HB_ERR_FUNCNAME, HB_ERR_ARGS_BASEPARAMS );
}

static void hb_nd_errBound( void )
{
   hb_errRT_BASE( EG_BOUND, 1132, NULL, hb_langDGetErrorDesc( EG_ARRACCESS ), HB_ERR_ARGS_BASEPARAMS );
}

/* allocate new ND array of given shape; data zeroed when fZero */
PHB_NDARRAY hb_nd_new( int iDim, const HB_SIZE * shape, HB_BOOL fZero, PHB_ITEM * ppItem )
{
   PHB_NDARRAY * ppArr = ( PHB_NDARRAY * ) hb_gcAllocate( sizeof( PHB_NDARRAY ), &s_gcNDFuncs );
   PHB_NDARRAY pArr = ( PHB_NDARRAY ) hb_xgrabz( sizeof( HB_NDARRAY ) );
   HB_SIZE nSize = 1, nAlloc;
   int i;

   pArr->iDim = iDim;
   for( i = 0; i < iDim; ++i )
   {
      pArr->shape[ i ] = shape[ i ];
      nSize *= shape[ i ];
   }
   pArr->nSize = nSize;
   /* always allocate at least one element so pData is never NULL */
   nAlloc = ( nSize ? nSize : 1 ) * sizeof( double );
   pArr->pData = ( double * ) ( fZero ? hb_xgrabz( nAlloc ) : hb_xgrab( nAlloc ) );
   *ppArr = pArr;
   *ppItem = hb_itemPutPtrGC( NULL, ppArr );
   return pArr;
}

PHB_NDARRAY hb_nd_new1( HB_SIZE nLen, HB_BOOL fZero, PHB_ITEM * ppItem )
{
   return hb_nd_new( 1, &nLen, fZero, ppItem );
}

PHB_NDARRAY hb_nd_new2( HB_SIZE nRows, HB_SIZE nCols, HB_BOOL fZero, PHB_ITEM * ppItem )
{
   HB_SIZE shape[ 2 ];

   shape[ 0 ] = nRows;
   shape[ 1 ] = nCols;
   return hb_nd_new( 2, shape, fZero, ppItem );
}

PHB_NDARRAY hb_nd_param( int iParam )
{
   PHB_NDARRAY * ppArr = ( PHB_NDARRAY * ) hb_parptrGC( &s_gcNDFuncs, iParam );

   if( ppArr )
      return *ppArr;
   else
   {
      /* TNDArray object (or any object with PND message holding ND pointer) */
      PHB_ITEM pObj = hb_param( iParam, HB_IT_OBJECT );

      if( pObj && hb_objHasMsg( pObj, "PND" ) )
         return hb_nd_itemArr( hb_objSendMsg( pObj, "PND", 0 ) );
   }
   return NULL;
}

/* ND array held by item or NULL */
PHB_NDARRAY hb_nd_itemArr( PHB_ITEM pItem )
{
   PHB_NDARRAY * ppArr = pItem ? ( PHB_NDARRAY * ) hb_itemGetPtrGC( pItem, &s_gcNDFuncs ) : NULL;

   return ppArr ? *ppArr : NULL;
}

static void hb_nd_strides( const HB_NDARRAY * pArr, HB_SIZE * st )
{
   int i;

   if( pArr->iDim > 0 )
   {
      st[ pArr->iDim - 1 ] = 1;
      for( i = pArr->iDim - 2; i >= 0; --i )
         st[ i ] = st[ i + 1 ] * pArr->shape[ i + 1 ];
   }
}

/* shape parameter: number (1D length) or array of numbers;
 * fReshape allows one -1 element (returned in *piNeg, else -1) */
static int hb_nd_parShape( int iParam, HB_SIZE * shape, HB_BOOL fReshape, int * piNeg )
{
   if( piNeg )
      *piNeg = -1;

   if( HB_ISNUM( iParam ) )
   {
      HB_ISIZ n = hb_parns( iParam );

      if( n >= 0 )
      {
         shape[ 0 ] = ( HB_SIZE ) n;
         return 1;
      }
      if( fReshape && n == -1 )
      {
         *piNeg = 0;
         shape[ 0 ] = 0;
         return 1;
      }
   }
   else if( HB_ISARRAY( iParam ) )
   {
      PHB_ITEM pArr = hb_param( iParam, HB_IT_ARRAY );
      HB_SIZE nLen = hb_arrayLen( pArr ), i;

      if( nLen >= 1 && nLen <= HB_ND_MAXDIM )
      {
         for( i = 0; i < nLen; ++i )
         {
            HB_ISIZ n;

            if( ! ( hb_arrayGetType( pArr, i + 1 ) & HB_IT_NUMERIC ) )
               return 0;
            n = hb_arrayGetNS( pArr, i + 1 );
            if( n >= 0 )
               shape[ i ] = ( HB_SIZE ) n;
            else if( fReshape && n == -1 && *piNeg == -1 )
            {
               *piNeg = ( int ) i;
               shape[ i ] = 0;
            }
            else
               return 0;
         }
         return ( int ) nLen;
      }
   }
   return 0;
}

static PHB_ITEM hb_nd_shapeArray( const HB_NDARRAY * pArr )
{
   PHB_ITEM pShape = hb_itemArrayNew( pArr->iDim );
   int i;

   for( i = 0; i < pArr->iDim; ++i )
      hb_arraySetNS( pShape, i + 1, ( HB_ISIZ ) pArr->shape[ i ] );
   return pShape;
}

/* resolve 1-based (negative = from end) index into 0-based, -1 on error */
static HB_ISIZ hb_nd_index( HB_ISIZ nIdx, HB_SIZE nLen )
{
   if( nIdx < 0 )
      nIdx += ( HB_ISIZ ) nLen + 1;
   if( nIdx >= 1 && ( HB_SIZE ) nIdx <= nLen )
      return nIdx - 1;
   return -1;
}

/* operand: ND array or number (as 1 element array) */
static PHB_NDARRAY hb_nd_operand( int iParam, PHB_NDARRAY pTmp, double * pdScalar )
{
   PHB_NDARRAY pArr = hb_nd_param( iParam );

   if( ! pArr && HB_ISNUM( iParam ) )
   {
      *pdScalar = hb_parnd( iParam );
      pTmp->iDim = 1;
      pTmp->nSize = 1;
      pTmp->shape[ 0 ] = 1;
      pTmp->pData = pdScalar;
      pArr = pTmp;
   }
   return pArr;
}

/* NumPy broadcasting: result shape + element strides (0 for broadcast dims) */
static HB_BOOL hb_nd_broadcast( int iCount, const HB_NDARRAY ** pArrs,
                                int * piDim, HB_SIZE * shape,
                                HB_SIZE ( * strides )[ HB_ND_MAXDIM ] )
{
   int iDim = 0, i, j;

   for( j = 0; j < iCount; ++j )
      if( pArrs[ j ]->iDim > iDim )
         iDim = pArrs[ j ]->iDim;

   for( i = 0; i < iDim; ++i )   /* i - result axis */
   {
      HB_SIZE nDim = 1;

      for( j = 0; j < iCount; ++j )
      {
         int k = i - ( iDim - pArrs[ j ]->iDim );
         HB_SIZE n = k >= 0 ? pArrs[ j ]->shape[ k ] : 1;

         if( n != 1 )
         {
            if( nDim != 1 && nDim != n )
               return HB_FALSE;
            nDim = n;
         }
      }
      shape[ i ] = nDim;
   }

   for( j = 0; j < iCount; ++j )
   {
      HB_SIZE nStride = 1;

      for( i = iDim - 1; i >= 0; --i )
      {
         int k = i - ( iDim - pArrs[ j ]->iDim );
         HB_SIZE n = k >= 0 ? pArrs[ j ]->shape[ k ] : 1;

         strides[ j ][ i ] = ( n == 1 ) ? 0 : nStride;
         nStride *= n;
      }
   }
   *piDim = iDim;
   return HB_TRUE;
}

/* ------------------------------------------------------------------ */
/* creation / conversion                                               */
/* ------------------------------------------------------------------ */

/* nd_Create( <nLen>|<aShape> [, <nFill>=0] ) -> <pND> */
HB_FUNC( ND_CREATE )
{
   HB_SIZE shape[ HB_ND_MAXDIM ] = { 0 };
   int iDim = hb_nd_parShape( 1, shape, HB_FALSE, NULL );

   if( iDim && ( HB_ISNIL( 2 ) || HB_ISNUM( 2 ) ) )
   {
      double dFill = hb_parnd( 2 );
      PHB_ITEM pItem;
      PHB_NDARRAY pArr = hb_nd_new( iDim, shape, dFill == 0, &pItem );

      if( dFill != 0 )
      {
         HB_SIZE n;

         for( n = 0; n < pArr->nSize; ++n )
            pArr->pData[ n ] = dFill;
      }
      hb_itemReturnRelease( pItem );
   }
   else
      hb_nd_errArg();
}

/* nd_Zeros( <nLen>|<aShape> ) -> <pND> */
HB_FUNC( ND_ZEROS )
{
   HB_SIZE shape[ HB_ND_MAXDIM ] = { 0 };
   int iDim = hb_nd_parShape( 1, shape, HB_FALSE, NULL );

   if( iDim )
   {
      PHB_ITEM pItem;

      hb_nd_new( iDim, shape, HB_TRUE, &pItem );
      hb_itemReturnRelease( pItem );
   }
   else
      hb_nd_errArg();
}

/* nd_Ones( <nLen>|<aShape> ) -> <pND> */
HB_FUNC( ND_ONES )
{
   HB_SIZE shape[ HB_ND_MAXDIM ] = { 0 };
   int iDim = hb_nd_parShape( 1, shape, HB_FALSE, NULL );

   if( iDim )
   {
      PHB_ITEM pItem;
      PHB_NDARRAY pArr = hb_nd_new( iDim, shape, HB_FALSE, &pItem );
      HB_SIZE n;

      for( n = 0; n < pArr->nSize; ++n )
         pArr->pData[ n ] = 1;
      hb_itemReturnRelease( pItem );
   }
   else
      hb_nd_errArg();
}

/* nd_Eye( <nRows> [, <nCols>=nRows] ) -> <pND>  identity matrix */
HB_FUNC( ND_EYE )
{
   if( HB_ISNUM( 1 ) && hb_parns( 1 ) >= 0 && ( HB_ISNIL( 2 ) || ( HB_ISNUM( 2 ) && hb_parns( 2 ) >= 0 ) ) )
   {
      HB_SIZE shape[ 2 ], n;
      PHB_ITEM pItem;
      PHB_NDARRAY pArr;

      shape[ 0 ] = ( HB_SIZE ) hb_parns( 1 );
      shape[ 1 ] = HB_ISNUM( 2 ) ? ( HB_SIZE ) hb_parns( 2 ) : shape[ 0 ];
      pArr = hb_nd_new( 2, shape, HB_TRUE, &pItem );
      for( n = 0; n < shape[ 0 ] && n < shape[ 1 ]; ++n )
         pArr->pData[ n * shape[ 1 ] + n ] = 1;
      hb_itemReturnRelease( pItem );
   }
   else
      hb_nd_errArg();
}

/* infer shape of nested Harbour array */
static int hb_nd_inferShape( PHB_ITEM pArr, HB_SIZE * shape )
{
   int iDim = 0;

   while( pArr && HB_IS_ARRAY( pArr ) )
   {
      if( iDim == HB_ND_MAXDIM )
         return 0;
      shape[ iDim++ ] = hb_arrayLen( pArr );
      if( hb_arrayLen( pArr ) == 0 )
         break;
      pArr = hb_arrayGetItemPtr( pArr, 1 );
   }
   return iDim;
}

static HB_BOOL hb_nd_fillFrom( PHB_ITEM pArr, int iLev, int iDim, const HB_SIZE * shape, double ** ppDst )
{
   HB_SIZE n, nLen = hb_arrayLen( pArr );

   if( nLen != shape[ iLev ] )
      return HB_FALSE;

   for( n = 1; n <= nLen; ++n )
   {
      PHB_ITEM pItem = hb_arrayGetItemPtr( pArr, n );

      if( iLev == iDim - 1 )
      {
         if( ! HB_IS_NUMERIC( pItem ) )
            return HB_FALSE;
         *( *ppDst )++ = hb_itemGetND( pItem );
      }
      else if( ! HB_IS_ARRAY( pItem ) ||
               ! hb_nd_fillFrom( pItem, iLev + 1, iDim, shape, ppDst ) )
         return HB_FALSE;
   }
   return HB_TRUE;
}

/* nd_FromArray( <aNumbers> | <aNestedArrays> ) -> <pND>
 * { 1, 2, 3 } -> shape {3}, { { 1, 2 }, { 3, 4 } } -> shape {2,2} */
HB_FUNC( ND_FROMARRAY )
{
   PHB_ITEM pSrc = hb_nd_param( 1 ) ? NULL : hb_param( 1, HB_IT_ARRAY );
   HB_SIZE shape[ HB_ND_MAXDIM ] = { 0 };
   int iDim = pSrc ? hb_nd_inferShape( pSrc, shape ) : 0;

   if( iDim )
   {
      PHB_ITEM pItem;
      PHB_NDARRAY pArr = hb_nd_new( iDim, shape, HB_FALSE, &pItem );
      double * pDst = pArr->pData;

      if( pArr->nSize == 0 || hb_nd_fillFrom( pSrc, 0, iDim, shape, &pDst ) )
         hb_itemReturnRelease( pItem );
      else
      {
         hb_itemRelease( pItem );
         hb_errRT_BASE_SubstR( EG_ARG, 3012, "not a regular numeric array", HB_ERR_FUNCNAME, HB_ERR_ARGS_BASEPARAMS );
      }
   }
   else
      hb_nd_errArg();
}

static PHB_ITEM hb_nd_toArray( const double ** ppSrc, int iLev, const HB_NDARRAY * pArr )
{
   HB_SIZE n, nLen = pArr->shape[ iLev ];
   PHB_ITEM pDst = hb_itemArrayNew( nLen );

   for( n = 1; n <= nLen; ++n )
   {
      if( iLev == pArr->iDim - 1 )
         hb_arraySetND( pDst, n, *( *ppSrc )++ );
      else
      {
         PHB_ITEM pSub = hb_nd_toArray( ppSrc, iLev + 1, pArr );
         hb_arraySetForward( pDst, n, pSub );
         hb_itemRelease( pSub );
      }
   }
   return pDst;
}

/* nd_ToArray( <pND> ) -> <aNumbers> | <aNestedArrays> */
HB_FUNC( ND_TOARRAY )
{
   PHB_NDARRAY pArr = hb_nd_param( 1 );

   if( pArr )
   {
      const double * pSrc = pArr->pData;
      hb_itemReturnRelease( hb_nd_toArray( &pSrc, 0, pArr ) );
   }
   else
      hb_nd_errArg();
}

/* nd_Range( <nFrom>, <nTo> [, <nStep>=1] ) -> <pND>  (inclusive, like FOR..NEXT) */
HB_FUNC( ND_RANGE )
{
   double dStep = HB_ISNUM( 3 ) ? hb_parnd( 3 ) : 1;

   if( HB_ISNUM( 1 ) && HB_ISNUM( 2 ) && dStep != 0 )
   {
      double dFrom = hb_parnd( 1 ), dTo = hb_parnd( 2 );
      double dCount = floor( ( dTo - dFrom ) / dStep + 1e-9 ) + 1;
      HB_SIZE nLen = dCount > 0 ? ( HB_SIZE ) dCount : 0, n;
      PHB_ITEM pItem;
      PHB_NDARRAY pArr = hb_nd_new1( nLen, HB_FALSE, &pItem );

      for( n = 0; n < nLen; ++n )
         pArr->pData[ n ] = dFrom + ( double ) n * dStep;
      hb_itemReturnRelease( pItem );
   }
   else
      hb_nd_errArg();
}

/* nd_Linspace( <nFrom>, <nTo>, <nCount> ) -> <pND>  (both ends included) */
HB_FUNC( ND_LINSPACE )
{
   if( HB_ISNUM( 1 ) && HB_ISNUM( 2 ) && HB_ISNUM( 3 ) && hb_parns( 3 ) >= 0 )
   {
      double dFrom = hb_parnd( 1 ), dTo = hb_parnd( 2 );
      HB_SIZE nLen = ( HB_SIZE ) hb_parns( 3 ), n;
      PHB_ITEM pItem;
      PHB_NDARRAY pArr = hb_nd_new1( nLen, HB_FALSE, &pItem );

      for( n = 0; n < nLen; ++n )
         pArr->pData[ n ] = nLen == 1 ? dFrom :
                            dFrom + ( dTo - dFrom ) * ( double ) n / ( double ) ( nLen - 1 );
      hb_itemReturnRelease( pItem );
   }
   else
      hb_nd_errArg();
}

/* nd_Copy( <pND> ) -> <pND> */
HB_FUNC( ND_COPY )
{
   PHB_NDARRAY pSrc = hb_nd_param( 1 );

   if( pSrc )
   {
      PHB_ITEM pItem;
      PHB_NDARRAY pArr = hb_nd_new( pSrc->iDim, pSrc->shape, HB_FALSE, &pItem );

      memcpy( pArr->pData, pSrc->pData, pSrc->nSize * sizeof( double ) );
      hb_itemReturnRelease( pItem );
   }
   else
      hb_nd_errArg();
}

/* ------------------------------------------------------------------ */
/* information                                                         */
/* ------------------------------------------------------------------ */

/* nd_IsND( <xValue> ) -> <lIsNDArray> */
HB_FUNC( ND_ISND )
{
   hb_retl( hb_nd_param( 1 ) != NULL );
}

/* nd_Shape( <pND> ) -> <aShape> */
HB_FUNC( ND_SHAPE )
{
   PHB_NDARRAY pArr = hb_nd_param( 1 );

   if( pArr )
      hb_itemReturnRelease( hb_nd_shapeArray( pArr ) );
   else
      hb_nd_errArg();
}

/* nd_NDim( <pND> ) -> <nDimensions> */
HB_FUNC( ND_NDIM )
{
   PHB_NDARRAY pArr = hb_nd_param( 1 );

   if( pArr )
      hb_retni( pArr->iDim );
   else
      hb_nd_errArg();
}

/* nd_Size( <pND> ) -> <nTotalElements> */
HB_FUNC( ND_SIZE )
{
   PHB_NDARRAY pArr = hb_nd_param( 1 );

   if( pArr )
      hb_retns( ( HB_ISIZ ) pArr->nSize );
   else
      hb_nd_errArg();
}

/* nd_Len( <pND> ) -> <nLenOfFirstAxis>  (like Python len()) */
HB_FUNC( ND_LEN )
{
   PHB_NDARRAY pArr = hb_nd_param( 1 );

   if( pArr )
      hb_retns( ( HB_ISIZ ) pArr->shape[ 0 ] );
   else
      hb_nd_errArg();
}

/* ------------------------------------------------------------------ */
/* element access                                                      */
/* ------------------------------------------------------------------ */

/* compute offset of index params iFirst..iFirst+iCount-1, returns block size
 * (elements under that position) or (HB_SIZE) -1 on bound error */
static HB_SIZE hb_nd_offset( const HB_NDARRAY * pArr, int iFirst, int iCount, HB_SIZE * pnOffset )
{
   HB_SIZE st[ HB_ND_MAXDIM ], nOffset = 0;
   int i;

   hb_nd_strides( pArr, st );
   for( i = 0; i < iCount; ++i )
   {
      HB_ISIZ nIdx = hb_nd_index( hb_parns( iFirst + i ), pArr->shape[ i ] );

      if( nIdx < 0 )
         return ( HB_SIZE ) -1;
      nOffset += ( HB_SIZE ) nIdx * st[ i ];
   }
   *pnOffset = nOffset;
   return iCount == 0 ? pArr->nSize : st[ iCount - 1 ];
}

static HB_BOOL hb_nd_numParams( int iFirst, int iCount )
{
   int i;

   for( i = 0; i < iCount; ++i )
      if( ! HB_ISNUM( iFirst + i ) )
         return HB_FALSE;
   return HB_TRUE;
}

/* nd_Get( <pND>, <nIdx1> [, <nIdx2>, ...] ) -> <nValue> | <pNDSubArray>
 * with fewer indexes than dimensions returns sub array (e.g. matrix row) */
HB_FUNC( ND_GET )
{
   PHB_NDARRAY pArr = hb_nd_param( 1 );
   int iCount = hb_pcount() - 1;

   if( pArr && iCount >= 1 && iCount <= pArr->iDim && hb_nd_numParams( 2, iCount ) )
   {
      HB_SIZE nOffset = 0;
      HB_SIZE nBlock = hb_nd_offset( pArr, 2, iCount, &nOffset );

      if( nBlock == ( HB_SIZE ) -1 )
         hb_nd_errBound();
      else if( iCount == pArr->iDim )
         hb_retnd( pArr->pData[ nOffset ] );
      else
      {
         PHB_ITEM pItem;
         PHB_NDARRAY pSub = hb_nd_new( pArr->iDim - iCount, pArr->shape + iCount, HB_FALSE, &pItem );

         memcpy( pSub->pData, pArr->pData + nOffset, nBlock * sizeof( double ) );
         hb_itemReturnRelease( pItem );
      }
   }
   else
      hb_nd_errArg();
}

/* nd_Set( <pND>, <nIdx1> [, <nIdx2>, ...], <nValue>|<pND> ) -> <pND>
 * with fewer indexes than dimensions fills the whole sub array with number
 * or copies values from ND array of the same size */
HB_FUNC( ND_SET )
{
   PHB_NDARRAY pArr = hb_nd_param( 1 );
   int iCount = hb_pcount() - 2;

   if( pArr && iCount >= 1 && iCount <= pArr->iDim && hb_nd_numParams( 2, iCount ) )
   {
      PHB_NDARRAY pVal = hb_nd_param( iCount + 2 );
      HB_SIZE nOffset = 0, n;
      HB_SIZE nBlock = hb_nd_offset( pArr, 2, iCount, &nOffset );

      if( nBlock == ( HB_SIZE ) -1 )
         hb_nd_errBound();
      else if( HB_ISNUM( iCount + 2 ) )
      {
         double d = hb_parnd( iCount + 2 );

         for( n = 0; n < nBlock; ++n )
            pArr->pData[ nOffset + n ] = d;
         hb_itemReturn( hb_param( 1, HB_IT_POINTER ) );
      }
      else if( pVal && pVal->nSize == nBlock )
      {
         memmove( pArr->pData + nOffset, pVal->pData, nBlock * sizeof( double ) );
         hb_itemReturn( hb_param( 1, HB_IT_POINTER ) );
      }
      else
         hb_nd_errArg();
   }
   else
      hb_nd_errArg();
}

/* nd_Fill( <pND>, <nValue> ) -> <pND>  (in place) */
HB_FUNC( ND_FILL )
{
   PHB_NDARRAY pArr = hb_nd_param( 1 );

   if( pArr && HB_ISNUM( 2 ) )
   {
      double dVal = hb_parnd( 2 );
      HB_SIZE n;

      for( n = 0; n < pArr->nSize; ++n )
         pArr->pData[ n ] = dVal;
      hb_itemReturn( hb_param( 1, HB_IT_POINTER ) );
   }
   else
      hb_nd_errArg();
}

/* nd_Slice( <pND>, <xAxis1> [, <xAxis2>, ...] ) -> <pND> | <nValue>
 * each <xAxis> is:
 *    NIL                         - whole axis
 *    <nIndex>                    - single position, axis is removed
 *    { [<nFrom>], [<nTo>] [, <nStep>] } - inclusive range, negative = from end,
 *                                  negative step reverses
 * missing trailing axes = whole axis */
HB_FUNC( ND_SLICE )
{
   PHB_NDARRAY pArr = hb_nd_param( 1 );
   int iCount = hb_pcount() - 1;

   if( pArr && iCount <= pArr->iDim )
   {
      HB_ISIZ start[ HB_ND_MAXDIM ], step[ HB_ND_MAXDIM ];
      HB_SIZE count[ HB_ND_MAXDIM ], st[ HB_ND_MAXDIM ], cnt[ HB_ND_MAXDIM ];
      HB_SIZE shape[ HB_ND_MAXDIM ] = { 0 };
      int i, iDim = 0;

      hb_nd_strides( pArr, st );
      for( i = 0; i < pArr->iDim; ++i )
      {
         HB_ISIZ nLen = ( HB_ISIZ ) pArr->shape[ i ];
         int iParam = i + 2;

         if( i >= iCount || HB_ISNIL( iParam ) )
         {
            start[ i ] = 0;
            step[ i ] = 1;
            count[ i ] = ( HB_SIZE ) nLen;
            shape[ iDim++ ] = count[ i ];
         }
         else if( HB_ISNUM( iParam ) )
         {
            HB_ISIZ nIdx = hb_nd_index( hb_parns( iParam ), pArr->shape[ i ] );

            if( nIdx < 0 )
            {
               hb_nd_errBound();
               return;
            }
            start[ i ] = nIdx;
            step[ i ] = 1;
            count[ i ] = 1;            /* axis dropped */
         }
         else if( HB_ISARRAY( iParam ) )
         {
            PHB_ITEM pRange = hb_param( iParam, HB_IT_ARRAY );
            HB_ISIZ nStep = hb_arrayGetNS( pRange, 3 ), nFrom, nTo;

            if( nStep == 0 )
               nStep = 1;
            if( hb_arrayGetType( pRange, 1 ) & HB_IT_NUMERIC )
            {
               nFrom = hb_arrayGetNS( pRange, 1 );
               nFrom = nFrom < 0 ? nFrom + nLen : nFrom - 1;
            }
            else
               nFrom = nStep > 0 ? 0 : nLen - 1;
            if( hb_arrayGetType( pRange, 2 ) & HB_IT_NUMERIC )
            {
               nTo = hb_arrayGetNS( pRange, 2 );
               nTo = nTo < 0 ? nTo + nLen : nTo - 1;
            }
            else
               nTo = nStep > 0 ? nLen - 1 : 0;

            /* clip to valid range like Python slicing */
            if( nFrom < 0 ) nFrom = 0;
            if( nFrom > nLen - 1 ) nFrom = nLen - 1;
            if( nTo < 0 ) nTo = nStep > 0 ? -1 : 0;
            if( nTo > nLen - 1 ) nTo = nLen - 1;

            start[ i ] = nFrom;
            step[ i ] = nStep;
            if( nLen == 0 )
               count[ i ] = 0;
            else if( nStep > 0 )
               count[ i ] = nTo >= nFrom ? ( HB_SIZE ) ( ( nTo - nFrom ) / nStep + 1 ) : 0;
            else
               count[ i ] = nFrom >= nTo ? ( HB_SIZE ) ( ( nFrom - nTo ) / ( -nStep ) + 1 ) : 0;
            shape[ iDim++ ] = count[ i ];
         }
         else
         {
            hb_nd_errArg();
            return;
         }
      }

      if( iDim == 0 )   /* all axes indexed -> single value */
      {
         HB_SIZE nOffset = 0;

         for( i = 0; i < pArr->iDim; ++i )
            nOffset += ( HB_SIZE ) start[ i ] * st[ i ];
         hb_retnd( pArr->pData[ nOffset ] );
      }
      else
      {
         PHB_ITEM pItem;
         PHB_NDARRAY pRes = hb_nd_new( iDim, shape, HB_FALSE, &pItem );

         if( pRes->nSize )
         {
            HB_SIZE n, nOffset = 0;
            int iLast = pArr->iDim - 1;

            for( i = 0; i < pArr->iDim; ++i )
            {
               cnt[ i ] = 0;
               nOffset += ( HB_SIZE ) start[ i ] * st[ i ];
            }
            for( n = 0; n < pRes->nSize; ++n )
            {
               pRes->pData[ n ] = pArr->pData[ nOffset ];
               for( i = iLast; i >= 0; --i )
               {
                  if( ++cnt[ i ] < count[ i ] )
                  {
                     nOffset += ( HB_SIZE ) ( step[ i ] * ( HB_ISIZ ) st[ i ] );
                     break;
                  }
                  nOffset -= ( HB_SIZE ) ( step[ i ] * ( HB_ISIZ ) st[ i ] * ( HB_ISIZ ) ( count[ i ] - 1 ) );
                  cnt[ i ] = 0;
               }
            }
         }
         hb_itemReturnRelease( pItem );
      }
   }
   else
      hb_nd_errArg();
}

/* ------------------------------------------------------------------ */
/* shape manipulation                                                  */
/* ------------------------------------------------------------------ */

/* nd_Reshape( <pND>, <aShape> ) -> <pND>  (one dimension may be -1) */
HB_FUNC( ND_RESHAPE )
{
   PHB_NDARRAY pArr = hb_nd_param( 1 );
   HB_SIZE shape[ HB_ND_MAXDIM ] = { 0 };
   int iNeg, iDim = hb_nd_parShape( 2, shape, HB_TRUE, &iNeg );

   if( pArr && iDim )
   {
      HB_SIZE nSize = 1;
      int i;

      for( i = 0; i < iDim; ++i )
         if( i != iNeg )
            nSize *= shape[ i ];
      if( iNeg >= 0 && nSize != 0 && pArr->nSize % nSize == 0 )
      {
         shape[ iNeg ] = pArr->nSize / nSize;
         nSize = pArr->nSize;
      }
      if( nSize == pArr->nSize && ( iNeg < 0 || nSize != 0 || pArr->nSize == 0 ) )
      {
         PHB_ITEM pItem;
         PHB_NDARRAY pRes = hb_nd_new( iDim, shape, HB_FALSE, &pItem );

         memcpy( pRes->pData, pArr->pData, nSize * sizeof( double ) );
         hb_itemReturnRelease( pItem );
      }
      else
         hb_nd_errShape();
   }
   else
      hb_nd_errArg();
}

/* nd_Flatten( <pND> ) -> <pND>  1D copy */
HB_FUNC( ND_FLATTEN )
{
   PHB_NDARRAY pArr = hb_nd_param( 1 );

   if( pArr )
   {
      PHB_ITEM pItem;
      PHB_NDARRAY pRes = hb_nd_new1( pArr->nSize, HB_FALSE, &pItem );

      memcpy( pRes->pData, pArr->pData, pArr->nSize * sizeof( double ) );
      hb_itemReturnRelease( pItem );
   }
   else
      hb_nd_errArg();
}

/* nd_Transpose( <pND> ) -> <pND>  reverses axes (matrix transpose for 2D) */
HB_FUNC( ND_TRANSPOSE )
{
   PHB_NDARRAY pArr = hb_nd_param( 1 );

   if( pArr )
   {
      HB_SIZE shape[ HB_ND_MAXDIM ] = { 0 }, st[ HB_ND_MAXDIM ], cnt[ HB_ND_MAXDIM ];
      HB_SIZE n, nOffset = 0;
      PHB_ITEM pItem;
      PHB_NDARRAY pRes;
      int i, iDim = pArr->iDim;

      for( i = 0; i < iDim; ++i )
         shape[ i ] = pArr->shape[ iDim - 1 - i ];
      pRes = hb_nd_new( iDim, shape, HB_FALSE, &pItem );

      if( iDim == 2 )
      {
         HB_SIZE r, c, nR = pArr->shape[ 0 ], nC = pArr->shape[ 1 ];

         for( r = 0; r < nR; ++r )
            for( c = 0; c < nC; ++c )
               pRes->pData[ c * nR + r ] = pArr->pData[ r * nC + c ];
      }
      else if( pArr->nSize )
      {
         /* walk result in order; source stride for result axis i is
            source stride of axis (iDim-1-i) */
         HB_SIZE sst[ HB_ND_MAXDIM ];

         hb_nd_strides( pArr, sst );
         for( i = 0; i < iDim; ++i )
         {
            st[ i ] = sst[ iDim - 1 - i ];
            cnt[ i ] = 0;
         }
         for( n = 0; n < pRes->nSize; ++n )
         {
            pRes->pData[ n ] = pArr->pData[ nOffset ];
            for( i = iDim - 1; i >= 0; --i )
            {
               nOffset += st[ i ];
               if( ++cnt[ i ] < shape[ i ] )
                  break;
               nOffset -= st[ i ] * shape[ i ];
               cnt[ i ] = 0;
            }
         }
      }
      hb_itemReturnRelease( pItem );
   }
   else
      hb_nd_errArg();
}

/* nd_Concat( <pND1>, <pND2> [, <nAxis>=1] ) -> <pND> */
HB_FUNC( ND_CONCAT )
{
   PHB_NDARRAY pA = hb_nd_param( 1 );
   PHB_NDARRAY pB = hb_nd_param( 2 );
   int iAxis = HB_ISNUM( 3 ) ? hb_parni( 3 ) : 1;

   if( pA && pB && pA->iDim == pB->iDim && iAxis >= 1 && iAxis <= pA->iDim )
   {
      HB_SIZE shape[ HB_ND_MAXDIM ] = { 0 }, nOuter = 1, nInner = 1, nA, nB, n;
      int i;

      --iAxis;
      for( i = 0; i < pA->iDim; ++i )
      {
         if( i != iAxis && pA->shape[ i ] != pB->shape[ i ] )
         {
            hb_nd_errShape();
            return;
         }
         shape[ i ] = pA->shape[ i ];
         if( i < iAxis )
            nOuter *= pA->shape[ i ];
         else if( i > iAxis )
            nInner *= pA->shape[ i ];
      }
      shape[ iAxis ] = pA->shape[ iAxis ] + pB->shape[ iAxis ];
      nA = pA->shape[ iAxis ] * nInner;
      nB = pB->shape[ iAxis ] * nInner;
      {
         PHB_ITEM pItem;
         PHB_NDARRAY pRes = hb_nd_new( pA->iDim, shape, HB_FALSE, &pItem );
         double * pDst = pRes->pData;

         for( n = 0; n < nOuter; ++n )
         {
            memcpy( pDst, pA->pData + n * nA, nA * sizeof( double ) );
            pDst += nA;
            memcpy( pDst, pB->pData + n * nB, nB * sizeof( double ) );
            pDst += nB;
         }
         hb_itemReturnRelease( pItem );
      }
   }
   else
      hb_nd_errArg();
}

/* ------------------------------------------------------------------ */
/* element-wise binary operations with broadcasting                    */
/* ------------------------------------------------------------------ */

#define HB_ND_ADD    0
#define HB_ND_SUB    1
#define HB_ND_MUL    2
#define HB_ND_DIV    3
#define HB_ND_POW    4
#define HB_ND_MAXIM  5
#define HB_ND_MINIM  6
#define HB_ND_GT     7
#define HB_ND_GE     8
#define HB_ND_LT     9
#define HB_ND_LE     10
#define HB_ND_EQ     11
#define HB_ND_NE     12
#define HB_ND_MOD    13

/* a, b steps are 0 (broadcast) or 1; specialized loops vectorize well */
#define HB_ND_KLOOP( EXPR ) \
   do { \
      if( sa && sb ) \
         for( i = 0; i < n; ++i ) { double x = a[ i ], y = b[ i ]; r[ i ] = ( EXPR ); } \
      else if( sa ) \
         { double y = *b; for( i = 0; i < n; ++i ) { double x = a[ i ]; r[ i ] = ( EXPR ); } } \
      else if( sb ) \
         { double x = *a; for( i = 0; i < n; ++i ) { double y = b[ i ]; r[ i ] = ( EXPR ); } } \
      else \
         { double x = *a, y = *b, v = ( EXPR ); for( i = 0; i < n; ++i ) r[ i ] = v; } \
   } while( 0 )

static double hb_nd_fmod( double x, double y )
{
   /* Python/NumPy semantic: result has the sign of divisor */
   double m = fmod( x, y );

   if( m != 0 && ( ( m < 0 ) != ( y < 0 ) ) )
      m += y;
   return m;
}

static void hb_nd_kernel( int iOp, const double * a, HB_SIZE sa,
                          const double * b, HB_SIZE sb, double * r, HB_SIZE n )
{
   HB_SIZE i;

   switch( iOp )
   {
      case HB_ND_ADD:   HB_ND_KLOOP( x + y ); break;
      case HB_ND_SUB:   HB_ND_KLOOP( x - y ); break;
      case HB_ND_MUL:   HB_ND_KLOOP( x * y ); break;
      case HB_ND_DIV:   HB_ND_KLOOP( x / y ); break;
      case HB_ND_POW:   HB_ND_KLOOP( pow( x, y ) ); break;
      case HB_ND_MAXIM: HB_ND_KLOOP( x >= y ? x : y ); break;
      case HB_ND_MINIM: HB_ND_KLOOP( x <= y ? x : y ); break;
      case HB_ND_GT:    HB_ND_KLOOP( x >  y ? 1.0 : 0.0 ); break;
      case HB_ND_GE:    HB_ND_KLOOP( x >= y ? 1.0 : 0.0 ); break;
      case HB_ND_LT:    HB_ND_KLOOP( x <  y ? 1.0 : 0.0 ); break;
      case HB_ND_LE:    HB_ND_KLOOP( x <= y ? 1.0 : 0.0 ); break;
      case HB_ND_EQ:    HB_ND_KLOOP( x == y ? 1.0 : 0.0 ); break;
      case HB_ND_NE:    HB_ND_KLOOP( x != y ? 1.0 : 0.0 ); break;
      case HB_ND_MOD:   HB_ND_KLOOP( hb_nd_fmod( x, y ) ); break;
   }
}

static void hb_nd_binop( int iOp )
{
   HB_NDARRAY tmpA, tmpB;
   double dA, dB;
   PHB_NDARRAY pA = hb_nd_operand( 1, &tmpA, &dA );
   PHB_NDARRAY pB = hb_nd_operand( 2, &tmpB, &dB );

   if( pA && pB && ( pA != &tmpA || pB != &tmpB ) )
   {
      const HB_NDARRAY * ops[ 2 ];
      HB_SIZE strides[ 2 ][ HB_ND_MAXDIM ], shape[ HB_ND_MAXDIM ];
      int iDim;

      ops[ 0 ] = pA;
      ops[ 1 ] = pB;
      if( hb_nd_broadcast( 2, ops, &iDim, shape, strides ) )
      {
         PHB_ITEM pItem;
         PHB_NDARRAY pR = hb_nd_new( iDim, shape, HB_FALSE, &pItem );

         if( pR->nSize )
         {
            HB_SIZE nInner = shape[ iDim - 1 ], nOuter = pR->nSize / nInner;
            HB_SIZE cnt[ HB_ND_MAXDIM ], oa = 0, ob = 0, n;
            int i;

            for( i = 0; i < iDim; ++i )
               cnt[ i ] = 0;
            for( n = 0; n < nOuter; ++n )
            {
               hb_nd_kernel( iOp, pA->pData + oa, strides[ 0 ][ iDim - 1 ],
                                  pB->pData + ob, strides[ 1 ][ iDim - 1 ],
                                  pR->pData + n * nInner, nInner );
               /* advance outer counters (all axes except last) */
               for( i = iDim - 2; i >= 0; --i )
               {
                  oa += strides[ 0 ][ i ];
                  ob += strides[ 1 ][ i ];
                  if( ++cnt[ i ] < shape[ i ] )
                     break;
                  oa -= strides[ 0 ][ i ] * shape[ i ];
                  ob -= strides[ 1 ][ i ] * shape[ i ];
                  cnt[ i ] = 0;
               }
            }
         }
         hb_itemReturnRelease( pItem );
      }
      else
         hb_nd_errShape();
   }
   else
      hb_nd_errArg();
}

/* all take ( <pND>|<nNum>, <pND>|<nNum> ) -> <pND>, NumPy broadcasting */
HB_FUNC( ND_ADD )      { hb_nd_binop( HB_ND_ADD ); }
HB_FUNC( ND_SUB )      { hb_nd_binop( HB_ND_SUB ); }
HB_FUNC( ND_MUL )      { hb_nd_binop( HB_ND_MUL ); }
HB_FUNC( ND_DIV )      { hb_nd_binop( HB_ND_DIV ); }
HB_FUNC( ND_POWER )    { hb_nd_binop( HB_ND_POW ); }
HB_FUNC( ND_MOD )      { hb_nd_binop( HB_ND_MOD ); }
HB_FUNC( ND_MAXIMUM )  { hb_nd_binop( HB_ND_MAXIM ); }
HB_FUNC( ND_MINIMUM )  { hb_nd_binop( HB_ND_MINIM ); }
/* comparisons return 1/0 arrays (usable as masks) */
HB_FUNC( ND_GT )       { hb_nd_binop( HB_ND_GT ); }
HB_FUNC( ND_GE )       { hb_nd_binop( HB_ND_GE ); }
HB_FUNC( ND_LT )       { hb_nd_binop( HB_ND_LT ); }
HB_FUNC( ND_LE )       { hb_nd_binop( HB_ND_LE ); }
HB_FUNC( ND_EQ )       { hb_nd_binop( HB_ND_EQ ); }
HB_FUNC( ND_NE )       { hb_nd_binop( HB_ND_NE ); }

/* nd_Where( <pCond>, <pND>|<nNum>, <pND>|<nNum> ) -> <pND>
 * element from 2nd param where cond != 0, else from 3rd (broadcasting) */
HB_FUNC( ND_WHERE )
{
   HB_NDARRAY tmpC, tmpX, tmpY;
   double dC, dX, dY;
   PHB_NDARRAY pC = hb_nd_operand( 1, &tmpC, &dC );
   PHB_NDARRAY pX = hb_nd_operand( 2, &tmpX, &dX );
   PHB_NDARRAY pY = hb_nd_operand( 3, &tmpY, &dY );

   if( pC && pX && pY )
   {
      const HB_NDARRAY * ops[ 3 ];
      HB_SIZE strides[ 3 ][ HB_ND_MAXDIM ], shape[ HB_ND_MAXDIM ] = { 0 }, cnt[ HB_ND_MAXDIM ];
      int iDim, i;

      ops[ 0 ] = pC;
      ops[ 1 ] = pX;
      ops[ 2 ] = pY;
      if( hb_nd_broadcast( 3, ops, &iDim, shape, strides ) )
      {
         PHB_ITEM pItem;
         PHB_NDARRAY pR = hb_nd_new( iDim, shape, HB_FALSE, &pItem );
         HB_SIZE n, oc = 0, ox = 0, oy = 0;

         for( i = 0; i < iDim; ++i )
            cnt[ i ] = 0;
         for( n = 0; n < pR->nSize; ++n )
         {
            pR->pData[ n ] = pC->pData[ oc ] != 0 ? pX->pData[ ox ] : pY->pData[ oy ];
            for( i = iDim - 1; i >= 0; --i )
            {
               oc += strides[ 0 ][ i ];
               ox += strides[ 1 ][ i ];
               oy += strides[ 2 ][ i ];
               if( ++cnt[ i ] < shape[ i ] )
                  break;
               oc -= strides[ 0 ][ i ] * shape[ i ];
               ox -= strides[ 1 ][ i ] * shape[ i ];
               oy -= strides[ 2 ][ i ] * shape[ i ];
               cnt[ i ] = 0;
            }
         }
         hb_itemReturnRelease( pItem );
      }
      else
         hb_nd_errShape();
   }
   else
      hb_nd_errArg();
}

/* nd_Compress( <pND>, <pMask> ) -> <pND>  1D array of elements where mask != 0
 * (NumPy: a[mask]); mask must have the same size */
HB_FUNC( ND_COMPRESS )
{
   PHB_NDARRAY pArr = hb_nd_param( 1 );
   PHB_NDARRAY pMask = hb_nd_param( 2 );

   if( pArr && pMask && pArr->nSize == pMask->nSize )
   {
      HB_SIZE n, nCount = 0;
      PHB_ITEM pItem;
      PHB_NDARRAY pRes;

      for( n = 0; n < pMask->nSize; ++n )
         if( pMask->pData[ n ] != 0 )
            ++nCount;
      pRes = hb_nd_new1( nCount, HB_FALSE, &pItem );
      nCount = 0;
      for( n = 0; n < pArr->nSize; ++n )
         if( pMask->pData[ n ] != 0 )
            pRes->pData[ nCount++ ] = pArr->pData[ n ];
      hb_itemReturnRelease( pItem );
   }
   else
      hb_nd_errArg();
}

/* ------------------------------------------------------------------ */
/* element-wise math functions                                         */
/* ------------------------------------------------------------------ */

#define HB_ND_SQRT    0
#define HB_ND_EXP     1
#define HB_ND_LOG     2
#define HB_ND_LOG10   3
#define HB_ND_LOG2    4
#define HB_ND_SIN     5
#define HB_ND_COS     6
#define HB_ND_TAN     7
#define HB_ND_ASIN    8
#define HB_ND_ACOS    9
#define HB_ND_ATAN    10
#define HB_ND_SINH    11
#define HB_ND_COSH    12
#define HB_ND_TANH    13
#define HB_ND_ABS     14
#define HB_ND_FLOOR   15
#define HB_ND_CEIL    16
#define HB_ND_SIGN    17
#define HB_ND_NEG     18
#define HB_ND_SQUARE  19
#define HB_ND_RECIP   20
#define HB_ND_TRUNC   21

#define HB_ND_ULOOP( EXPR ) \
   for( i = 0; i < n; ++i ) { double x = a[ i ]; r[ i ] = ( EXPR ); }

static void hb_nd_unary( int iOp )
{
   PHB_NDARRAY pArr = hb_nd_param( 1 );

   if( pArr )
   {
      PHB_ITEM pItem;
      PHB_NDARRAY pRes = hb_nd_new( pArr->iDim, pArr->shape, HB_FALSE, &pItem );
      const double * a = pArr->pData;
      double * r = pRes->pData;
      HB_SIZE i, n = pArr->nSize;
      const double dLn2 = log( 2.0 );

      switch( iOp )
      {
         case HB_ND_SQRT:   HB_ND_ULOOP( sqrt( x ) ) break;
         case HB_ND_EXP:    HB_ND_ULOOP( exp( x ) ) break;
         case HB_ND_LOG:    HB_ND_ULOOP( log( x ) ) break;
         case HB_ND_LOG10:  HB_ND_ULOOP( log10( x ) ) break;
         case HB_ND_LOG2:   HB_ND_ULOOP( log( x ) / dLn2 ) break;
         case HB_ND_SIN:    HB_ND_ULOOP( sin( x ) ) break;
         case HB_ND_COS:    HB_ND_ULOOP( cos( x ) ) break;
         case HB_ND_TAN:    HB_ND_ULOOP( tan( x ) ) break;
         case HB_ND_ASIN:   HB_ND_ULOOP( asin( x ) ) break;
         case HB_ND_ACOS:   HB_ND_ULOOP( acos( x ) ) break;
         case HB_ND_ATAN:   HB_ND_ULOOP( atan( x ) ) break;
         case HB_ND_SINH:   HB_ND_ULOOP( sinh( x ) ) break;
         case HB_ND_COSH:   HB_ND_ULOOP( cosh( x ) ) break;
         case HB_ND_TANH:   HB_ND_ULOOP( tanh( x ) ) break;
         case HB_ND_ABS:    HB_ND_ULOOP( fabs( x ) ) break;
         case HB_ND_FLOOR:  HB_ND_ULOOP( floor( x ) ) break;
         case HB_ND_CEIL:   HB_ND_ULOOP( ceil( x ) ) break;
         case HB_ND_SIGN:   HB_ND_ULOOP( x > 0 ? 1.0 : ( x < 0 ? -1.0 : 0.0 ) ) break;
         case HB_ND_NEG:    HB_ND_ULOOP( -x ) break;
         case HB_ND_SQUARE: HB_ND_ULOOP( x * x ) break;
         case HB_ND_RECIP:  HB_ND_ULOOP( 1.0 / x ) break;
         case HB_ND_TRUNC:  HB_ND_ULOOP( x < 0 ? ceil( x ) : floor( x ) ) break;
      }
      hb_itemReturnRelease( pItem );
   }
   else
      hb_nd_errArg();
}

/* all take ( <pND> ) -> <pND> */
HB_FUNC( ND_SQRT )       { hb_nd_unary( HB_ND_SQRT ); }
HB_FUNC( ND_EXP )        { hb_nd_unary( HB_ND_EXP ); }
HB_FUNC( ND_LOG )        { hb_nd_unary( HB_ND_LOG ); }
HB_FUNC( ND_LOG10 )      { hb_nd_unary( HB_ND_LOG10 ); }
HB_FUNC( ND_LOG2 )       { hb_nd_unary( HB_ND_LOG2 ); }
HB_FUNC( ND_SIN )        { hb_nd_unary( HB_ND_SIN ); }
HB_FUNC( ND_COS )        { hb_nd_unary( HB_ND_COS ); }
HB_FUNC( ND_TAN )        { hb_nd_unary( HB_ND_TAN ); }
HB_FUNC( ND_ARCSIN )     { hb_nd_unary( HB_ND_ASIN ); }
HB_FUNC( ND_ARCCOS )     { hb_nd_unary( HB_ND_ACOS ); }
HB_FUNC( ND_ARCTAN )     { hb_nd_unary( HB_ND_ATAN ); }
HB_FUNC( ND_SINH )       { hb_nd_unary( HB_ND_SINH ); }
HB_FUNC( ND_COSH )       { hb_nd_unary( HB_ND_COSH ); }
HB_FUNC( ND_TANH )       { hb_nd_unary( HB_ND_TANH ); }
HB_FUNC( ND_ABS )        { hb_nd_unary( HB_ND_ABS ); }
HB_FUNC( ND_FLOOR )      { hb_nd_unary( HB_ND_FLOOR ); }
HB_FUNC( ND_CEIL )       { hb_nd_unary( HB_ND_CEIL ); }
HB_FUNC( ND_SIGN )       { hb_nd_unary( HB_ND_SIGN ); }
HB_FUNC( ND_NEGATIVE )   { hb_nd_unary( HB_ND_NEG ); }
HB_FUNC( ND_SQUARE )     { hb_nd_unary( HB_ND_SQUARE ); }
HB_FUNC( ND_RECIPROCAL ) { hb_nd_unary( HB_ND_RECIP ); }
HB_FUNC( ND_TRUNC )      { hb_nd_unary( HB_ND_TRUNC ); }

/* nd_Round( <pND> [, <nDecimals>=0] ) -> <pND>  (half away from zero, like Round()) */
HB_FUNC( ND_ROUND )
{
   PHB_NDARRAY pArr = hb_nd_param( 1 );

   if( pArr && ( HB_ISNIL( 2 ) || HB_ISNUM( 2 ) ) )
   {
      PHB_ITEM pItem;
      PHB_NDARRAY pRes = hb_nd_new( pArr->iDim, pArr->shape, HB_FALSE, &pItem );
      int iDec = hb_parni( 2 );
      HB_SIZE n;

      for( n = 0; n < pArr->nSize; ++n )
         pRes->pData[ n ] = hb_numRound( pArr->pData[ n ], iDec );
      hb_itemReturnRelease( pItem );
   }
   else
      hb_nd_errArg();
}

/* nd_Clip( <pND>, <nMin>, <nMax> ) -> <pND> */
HB_FUNC( ND_CLIP )
{
   PHB_NDARRAY pArr = hb_nd_param( 1 );

   if( pArr && HB_ISNUM( 2 ) && HB_ISNUM( 3 ) )
   {
      double dMin = hb_parnd( 2 ), dMax = hb_parnd( 3 );
      PHB_ITEM pItem;
      PHB_NDARRAY pRes = hb_nd_new( pArr->iDim, pArr->shape, HB_FALSE, &pItem );
      HB_SIZE n;

      for( n = 0; n < pArr->nSize; ++n )
      {
         double d = pArr->pData[ n ];
         pRes->pData[ n ] = d < dMin ? dMin : ( d > dMax ? dMax : d );
      }
      hb_itemReturnRelease( pItem );
   }
   else
      hb_nd_errArg();
}

/* ------------------------------------------------------------------ */
/* reductions (whole array or along an axis)                           */
/* ------------------------------------------------------------------ */

#define HB_ND_R_SUM     0
#define HB_ND_R_PROD    1
#define HB_ND_R_MEAN    2
#define HB_ND_R_MIN     3
#define HB_ND_R_MAX     4
#define HB_ND_R_VAR     5
#define HB_ND_R_STD     6
#define HB_ND_R_ARGMIN  7
#define HB_ND_R_ARGMAX  8
#define HB_ND_R_ALL     9
#define HB_ND_R_ANY     10
#define HB_ND_R_COUNT   11

/* reduce n elements with given stride; returns HB_FALSE when undefined
 * (empty input for min/max/mean, n <= ddof for var/std) */
static HB_BOOL hb_nd_reduceVec( int iOp, const double * p, HB_SIZE n, HB_SIZE nStride,
                                HB_SIZE nDDof, double * pdResult )
{
   HB_SIZE i;
   double d;

   switch( iOp )
   {
      case HB_ND_R_SUM:
      case HB_ND_R_MEAN:
         d = 0;
         if( nStride == 1 )
            for( i = 0; i < n; ++i ) d += p[ i ];
         else
            for( i = 0; i < n; ++i ) d += p[ i * nStride ];
         if( iOp == HB_ND_R_MEAN )
         {
            if( n == 0 )
               return HB_FALSE;
            d /= ( double ) n;
         }
         break;

      case HB_ND_R_PROD:
         d = 1;
         for( i = 0; i < n; ++i ) d *= p[ i * nStride ];
         break;

      case HB_ND_R_MIN:
      case HB_ND_R_MAX:
      case HB_ND_R_ARGMIN:
      case HB_ND_R_ARGMAX:
      {
         HB_SIZE nPos = 0;
         HB_BOOL fMax = iOp == HB_ND_R_MAX || iOp == HB_ND_R_ARGMAX;

         if( n == 0 )
            return HB_FALSE;
         d = p[ 0 ];
         for( i = 1; i < n && d == d; ++i )   /* NaN propagates (NumPy) */
         {
            double v = p[ i * nStride ];
            if( v != v || ( fMax ? v > d : v < d ) )
            {
               d = v;
               nPos = i;
            }
         }
         if( iOp == HB_ND_R_ARGMIN || iOp == HB_ND_R_ARGMAX )
            d = ( double ) ( nPos + 1 );   /* 1-based position */
         break;
      }

      case HB_ND_R_VAR:
      case HB_ND_R_STD:
      {
         double dMean = 0, dSum = 0, v;

         if( n <= nDDof )
            return HB_FALSE;
         for( i = 0; i < n; ++i ) dMean += p[ i * nStride ];
         dMean /= ( double ) n;
         for( i = 0; i < n; ++i )
         {
            v = p[ i * nStride ] - dMean;
            dSum += v * v;
         }
         d = dSum / ( double ) ( n - nDDof );
         if( iOp == HB_ND_R_STD )
            d = sqrt( d );
         break;
      }

      case HB_ND_R_ALL:
         d = 1;
         for( i = 0; i < n; ++i )
            if( p[ i * nStride ] == 0 ) { d = 0; break; }
         break;

      case HB_ND_R_ANY:
         d = 0;
         for( i = 0; i < n; ++i )
            if( p[ i * nStride ] != 0 ) { d = 1; break; }
         break;

      default: /* HB_ND_R_COUNT - count of non zero */
         d = 0;
         for( i = 0; i < n; ++i )
            if( p[ i * nStride ] != 0 ) d += 1;
         break;
   }
   *pdResult = d;
   return HB_TRUE;
}

/* as hb_nd_reduceVec(), with fNan NaN values are ignored
 * (positions from ArgMin/ArgMax still refer to the original data) */
static HB_BOOL hb_nd_reduceVecN( int iOp, const double * p, HB_SIZE n, HB_SIZE nStride,
                                 HB_SIZE nDDof, double * pdResult, HB_BOOL fNan )
{
   if( fNan )
   {
      HB_SIZE i, m = 0;

      for( i = 0; i < n; ++i )
         if( p[ i * nStride ] != p[ i * nStride ] )
            break;
      if( i < n )   /* some NaN present */
      {
         HB_BOOL fArg = iOp == HB_ND_R_ARGMIN || iOp == HB_ND_R_ARGMAX, fRet;
         double * buf = ( double * ) hb_xgrab( n * sizeof( double ) );
         HB_SIZE * pos = fArg ? ( HB_SIZE * ) hb_xgrab( n * sizeof( HB_SIZE ) ) : NULL;

         for( i = 0; i < n; ++i )
         {
            double v = p[ i * nStride ];

            if( v == v )
            {
               if( pos )
                  pos[ m ] = i;
               buf[ m++ ] = v;
            }
         }
         fRet = hb_nd_reduceVec( iOp, buf, m, 1, nDDof, pdResult );
         if( fRet && pos )
            *pdResult = ( double ) ( pos[ ( HB_SIZE ) *pdResult - 1 ] + 1 );
         if( pos )
            hb_xfree( pos );
         hb_xfree( buf );
         return fRet;
      }
   }
   return hb_nd_reduceVec( iOp, p, n, nStride, nDDof, pdResult );
}

/* generic reduction: ( <pND> [, <nAxis>] [, <nDDof>] )
 * without axis -> number (NIL when undefined),
 * with axis -> array with that axis removed (number for 1D input);
 * undefined results along axis are NaN */
static void hb_nd_reduceArr( PHB_NDARRAY pArr, int iOp, int iDDofParam, HB_BOOL fNan )
{
   HB_SIZE nDDof = 0;

   if( iDDofParam && HB_ISNUM( iDDofParam ) && hb_parns( iDDofParam ) >= 0 )
      nDDof = ( HB_SIZE ) hb_parns( iDDofParam );

   if( pArr && ( HB_ISNIL( 2 ) || HB_ISNUM( 2 ) ) )
   {
      int iAxis = HB_ISNUM( 2 ) ? hb_parni( 2 ) : 0;
      double d;

      if( iAxis < 0 )
         iAxis += pArr->iDim + 1;

      if( iAxis == 0 || pArr->iDim == 1 )
      {
         if( iAxis > 1 )
            hb_nd_errArg();
         else if( hb_nd_reduceVecN( iOp, pArr->pData, pArr->nSize, 1, nDDof, &d, fNan ) )
         {
            if( iOp == HB_ND_R_ARGMIN || iOp == HB_ND_R_ARGMAX || iOp == HB_ND_R_COUNT )
               hb_retns( ( HB_ISIZ ) d );
            else if( iOp == HB_ND_R_ALL || iOp == HB_ND_R_ANY )
               hb_retl( d != 0 );
            else
               hb_retnd( d );
         }
      }
      else if( iAxis <= pArr->iDim )
      {
         HB_SIZE shape[ HB_ND_MAXDIM ] = { 0 }, nOuter = 1, nInner = 1, nLen, o, in;
         PHB_ITEM pItem;
         PHB_NDARRAY pRes;
         int i, j = 0;

         --iAxis;
         for( i = 0; i < pArr->iDim; ++i )
         {
            if( i < iAxis )
               nOuter *= pArr->shape[ i ];
            else if( i > iAxis )
               nInner *= pArr->shape[ i ];
            if( i != iAxis )
               shape[ j++ ] = pArr->shape[ i ];
         }
         nLen = pArr->shape[ iAxis ];
         pRes = hb_nd_new( j, shape, HB_FALSE, &pItem );
         for( o = 0; o < nOuter; ++o )
         {
            for( in = 0; in < nInner; ++in )
            {
               if( ! hb_nd_reduceVecN( iOp, pArr->pData + o * nLen * nInner + in,
                                       nLen, nInner, nDDof, &d, fNan ) )
                  d = HB_ND_NAN;
               pRes->pData[ o * nInner + in ] = d;
            }
         }
         hb_itemReturnRelease( pItem );
      }
      else
         hb_nd_errArg();
   }
   else
      hb_nd_errArg();
}

static void hb_nd_reduceEx( int iOp, int iDDofParam, HB_BOOL fNan )
{
   hb_nd_reduceArr( hb_nd_param( 1 ), iOp, iDDofParam, fNan );
}

#define hb_nd_reduce( iOp, iDDofParam )  hb_nd_reduceEx( iOp, iDDofParam, HB_FALSE )

/* ( <pND> [, <nAxis>] ) -> <nValue> | <pND> */
HB_FUNC( ND_SUM )    { hb_nd_reduce( HB_ND_R_SUM, 0 ); }
HB_FUNC( ND_PROD )   { hb_nd_reduce( HB_ND_R_PROD, 0 ); }
HB_FUNC( ND_MEAN )   { hb_nd_reduce( HB_ND_R_MEAN, 0 ); }
HB_FUNC( ND_MIN )    { hb_nd_reduce( HB_ND_R_MIN, 0 ); }
HB_FUNC( ND_MAX )    { hb_nd_reduce( HB_ND_R_MAX, 0 ); }
/* 1-based position of min/max */
HB_FUNC( ND_ARGMIN ) { hb_nd_reduce( HB_ND_R_ARGMIN, 0 ); }
HB_FUNC( ND_ARGMAX ) { hb_nd_reduce( HB_ND_R_ARGMAX, 0 ); }
/* logical tests on non-zero values */
HB_FUNC( ND_ALL )    { hb_nd_reduce( HB_ND_R_ALL, 0 ); }
HB_FUNC( ND_ANY )    { hb_nd_reduce( HB_ND_R_ANY, 0 ); }
HB_FUNC( ND_COUNTNONZERO ) { hb_nd_reduce( HB_ND_R_COUNT, 0 ); }
/* ( <pND> [, <nAxis>] [, <nDDof>=0] ), nDDof = 1 for sample variance */
HB_FUNC( ND_VAR )    { hb_nd_reduce( HB_ND_R_VAR, 3 ); }
HB_FUNC( ND_STD )    { hb_nd_reduce( HB_ND_R_STD, 3 ); }

/* NaN ignoring variants (missing data), same parameters as above;
 * nd_NanSum() of only NaN values is 0, nd_NanMean()/Min()... undefined */
HB_FUNC( ND_NANSUM )    { hb_nd_reduceEx( HB_ND_R_SUM, 0, HB_TRUE ); }
HB_FUNC( ND_NANPROD )   { hb_nd_reduceEx( HB_ND_R_PROD, 0, HB_TRUE ); }
HB_FUNC( ND_NANMEAN )   { hb_nd_reduceEx( HB_ND_R_MEAN, 0, HB_TRUE ); }
HB_FUNC( ND_NANMIN )    { hb_nd_reduceEx( HB_ND_R_MIN, 0, HB_TRUE ); }
HB_FUNC( ND_NANMAX )    { hb_nd_reduceEx( HB_ND_R_MAX, 0, HB_TRUE ); }
HB_FUNC( ND_NANARGMIN ) { hb_nd_reduceEx( HB_ND_R_ARGMIN, 0, HB_TRUE ); }
HB_FUNC( ND_NANARGMAX ) { hb_nd_reduceEx( HB_ND_R_ARGMAX, 0, HB_TRUE ); }
HB_FUNC( ND_NANVAR )    { hb_nd_reduceEx( HB_ND_R_VAR, 3, HB_TRUE ); }
HB_FUNC( ND_NANSTD )    { hb_nd_reduceEx( HB_ND_R_STD, 3, HB_TRUE ); }

/* count of values that are not NaN: ( <pND> [, <nAxis>] ) */
HB_FUNC( ND_COUNTVALID )
{
   PHB_NDARRAY pArr = hb_nd_param( 1 );

   if( pArr )
   {
      /* sum of a 0/1 "is valid" copy */
      PHB_ITEM pItem;
      PHB_NDARRAY pV = hb_nd_new( pArr->iDim, pArr->shape, HB_FALSE, &pItem );
      HB_SIZE i;

      for( i = 0; i < pArr->nSize; ++i )
         pV->pData[ i ] = pArr->pData[ i ] == pArr->pData[ i ] ? 1 : 0;
      hb_nd_reduceArr( pV, HB_ND_R_SUM, 0, HB_FALSE );
      hb_itemRelease( pItem );
   }
   else
      hb_nd_errArg();
}

/* ------------------------------------------------------------------ */
/* products                                                            */
/* ------------------------------------------------------------------ */

/* nd_MatMul( <pND1>, <pND2> ) -> <pND> | <nValue>
 * (n,k) x (k,m) -> (n,m); (k) x (k,m) -> (m); (n,k) x (k) -> (n); (k) x (k) -> number */
HB_FUNC( ND_MATMUL )
{
   PHB_NDARRAY pA = hb_nd_param( 1 );
   PHB_NDARRAY pB = hb_nd_param( 2 );

   if( pA && pB && pA->iDim <= 2 && pB->iDim <= 2 )
   {
      HB_SIZE nN = pA->iDim == 2 ? pA->shape[ 0 ] : 1;
      HB_SIZE nK = pA->iDim == 2 ? pA->shape[ 1 ] : pA->shape[ 0 ];
      HB_SIZE nK2 = pB->shape[ 0 ];
      HB_SIZE nM = pB->iDim == 2 ? pB->shape[ 1 ] : 1;

      if( nK != nK2 )
         hb_nd_errShape();
      else if( pA->iDim == 1 && pB->iDim == 1 )
      {
         const double * a = pA->pData, * b = pB->pData;
         double d = 0;
         HB_SIZE i;

         for( i = 0; i < nK; ++i )
            d += a[ i ] * b[ i ];
         hb_retnd( d );
      }
      else
      {
         HB_SIZE shape[ 2 ] = { 0, 0 }, i, j, k;
         int iDim = 0;
         PHB_ITEM pItem;
         PHB_NDARRAY pR;
         const double * a = pA->pData, * b = pB->pData;
         double * r;

         if( pA->iDim == 2 )
            shape[ iDim++ ] = nN;
         if( pB->iDim == 2 )
            shape[ iDim++ ] = nM;
         pR = hb_nd_new( iDim, shape, HB_TRUE, &pItem );
         r = pR->pData;

         /* i-k-j order: inner loop runs over contiguous rows of b and r */
         for( i = 0; i < nN; ++i )
         {
            double * ri = r + i * nM;

            for( k = 0; k < nK; ++k )
            {
               double aik = a[ i * nK + k ];
               const double * bk = b + k * nM;

               if( aik != 0 )
                  for( j = 0; j < nM; ++j )
                     ri[ j ] += aik * bk[ j ];
            }
         }
         hb_itemReturnRelease( pItem );
      }
   }
   else
      hb_nd_errArg();
}

/* nd_Dot( <pND1>, <pND2> ) -> <nValue> | <pND>
 * 1D x 1D = inner product (number), otherwise same as nd_MatMul() */
HB_FUNC( ND_DOT )
{
   HB_FUNC_EXEC( ND_MATMUL );
}

/* nd_Outer( <pND1>, <pND2> ) -> <pND>  outer product of flattened inputs */
HB_FUNC( ND_OUTER )
{
   PHB_NDARRAY pA = hb_nd_param( 1 );
   PHB_NDARRAY pB = hb_nd_param( 2 );

   if( pA && pB )
   {
      HB_SIZE shape[ 2 ], i, j;
      PHB_ITEM pItem;
      PHB_NDARRAY pR;

      shape[ 0 ] = pA->nSize;
      shape[ 1 ] = pB->nSize;
      pR = hb_nd_new( 2, shape, HB_FALSE, &pItem );
      for( i = 0; i < shape[ 0 ]; ++i )
         for( j = 0; j < shape[ 1 ]; ++j )
            pR->pData[ i * shape[ 1 ] + j ] = pA->pData[ i ] * pB->pData[ j ];
      hb_itemReturnRelease( pItem );
   }
   else
      hb_nd_errArg();
}

/* ------------------------------------------------------------------ */
/* display                                                             */
/* ------------------------------------------------------------------ */

typedef struct
{
   char *  pBuf;
   HB_SIZE nLen;
   HB_SIZE nAlloc;
}
HB_ND_STRBUF;

static void hb_nd_strAdd( HB_ND_STRBUF * pStr, const char * szText, HB_SIZE nLen )
{
   if( pStr->nLen + nLen + 1 > pStr->nAlloc )
   {
      pStr->nAlloc = ( pStr->nLen + nLen + 1 ) * 2;
      pStr->pBuf = ( char * ) hb_xrealloc( pStr->pBuf, pStr->nAlloc );
   }
   memcpy( pStr->pBuf + pStr->nLen, szText, nLen );
   pStr->nLen += nLen;
}

static void hb_nd_strNested( HB_ND_STRBUF * pStr, const double ** ppSrc, int iLev,
                             const HB_NDARRAY * pArr, int iDec )
{
   HB_SIZE n, nLen = pArr->shape[ iLev ];
   char szNum[ 64 ];

   hb_nd_strAdd( pStr, "[", 1 );
   for( n = 0; n < nLen; ++n )
   {
      if( n )
         hb_nd_strAdd( pStr, ", ", 2 );
      if( iLev == pArr->iDim - 1 )
      {
         double d = *( *ppSrc )++;

         if( d != d )                       /* same text on every platform */
            hb_strncpy( szNum, "nan", sizeof( szNum ) - 1 );
         else if( d - d != 0 )
            hb_strncpy( szNum, d > 0 ? "inf" : "-inf", sizeof( szNum ) - 1 );
         else if( iDec >= 0 )
            hb_snprintf( szNum, sizeof( szNum ), "%.*f", iDec, d );
         else
            sprintf( szNum, "%.10g", d );  /* hb_snprintf() lacks %g; max ~25 chars */
         hb_nd_strAdd( pStr, szNum, strlen( szNum ) );
      }
      else
         hb_nd_strNested( pStr, ppSrc, iLev + 1, pArr, iDec );
   }
   hb_nd_strAdd( pStr, "]", 1 );
}

/* nd_ToString( <pND> [, <nDecimals>] ) -> <cText>  e.g. "[[1, 2], [3, 4]]" */
HB_FUNC( ND_TOSTRING )
{
   PHB_NDARRAY pArr = hb_nd_param( 1 );

   if( pArr && ( HB_ISNIL( 2 ) || HB_ISNUM( 2 ) ) )
   {
      HB_ND_STRBUF str;
      const double * pSrc = pArr->pData;

      str.nAlloc = 64;
      str.nLen = 0;
      str.pBuf = ( char * ) hb_xgrab( str.nAlloc );
      hb_nd_strNested( &str, &pSrc, 0, pArr, HB_ISNUM( 2 ) ? hb_parni( 2 ) : -1 );
      str.pBuf[ str.nLen ] = '\0';   /* hb_nd_strAdd() keeps room for it */
      hb_retclen_buffer( str.pBuf, str.nLen );
   }
   else
      hb_nd_errArg();
}

/* ------------------------------------------------------------------ */
/* numbers in scientific (E) notation                                  */
/* ------------------------------------------------------------------ */

/* nd_Val( <cNumber> ) -> <nValue>
 * like Val() but understands scientific notation: "4.33E-36", "1e5", "-2.5e+3"
 * (standard Val() silently ignores the exponent). Decimal point is '.' */
HB_FUNC( ND_VAL )
{
   const char * szText = hb_parc( 1 );

   if( szText )
   {
      char * pEnd;
      double d = strtod( szText, &pEnd );

      hb_retnd( pEnd == szText ? 0 : d );
   }
   else
      hb_nd_errArg();
}

/* nd_Str( <nValue> [, <nSignificantDigits>=15] ) -> <cText>
 * number as text, switching to E notation for very small/large values:
 * 4.33e-36, 1.5e+20, 123.456 (Str() shows 0.00 or ***** for these) */
HB_FUNC( ND_STR )
{
   if( HB_ISNUM( 1 ) && ( HB_ISNIL( 2 ) || HB_ISNUM( 2 ) ) )
   {
      int iDigits = HB_ISNUM( 2 ) ? hb_parni( 2 ) : 15;
      char szNum[ 64 ];

      if( iDigits < 1 )
         iDigits = 1;
      else if( iDigits > 17 )
         iDigits = 17;
      sprintf( szNum, "%.*g", iDigits, hb_parnd( 1 ) );  /* hb_snprintf() lacks %g; iDigits <= 17 */
      hb_retc( szNum );
   }
   else
      hb_nd_errArg();
}

/* ------------------------------------------------------------------ */
/* comparing whole arrays                                              */
/* ------------------------------------------------------------------ */

/* operands for IsClose/AllClose/ArrayEqual: two ND arrays of the same
 * shape, or ND array and number (either side). Returns HB_FALSE on bad
 * parameters; *pfShape is HB_FALSE when shapes differ */
static HB_BOOL hb_nd_closeArgs( PHB_NDARRAY * ppA, PHB_NDARRAY * ppB, double * pdA, double * pdB,
                                HB_BOOL * pfShape )
{
   PHB_NDARRAY pA = hb_nd_param( 1 ), pB = hb_nd_param( 2 );

   *pfShape = HB_TRUE;
   if( ( ! pA && ! HB_ISNUM( 1 ) ) || ( ! pB && ! HB_ISNUM( 2 ) ) || ( ! pA && ! pB ) )
      return HB_FALSE;
   if( pA && pB && ( pA->iDim != pB->iDim ||
                     memcmp( pA->shape, pB->shape, pA->iDim * sizeof( HB_SIZE ) ) != 0 ) )
      *pfShape = HB_FALSE;
   *ppA = pA;
   *ppB = pB;
   *pdA = pA ? 0 : hb_parnd( 1 );
   *pdB = pB ? 0 : hb_parnd( 2 );
   return HB_TRUE;
}

static HB_BOOL hb_nd_isClose( double a, double b, double rtol, double atol )
{
   if( a == b )      /* also equal infinities */
      return HB_TRUE;
   if( a != a || b != b || a - a != 0 || b - b != 0 )
      return HB_FALSE;
   return fabs( a - b ) <= atol + rtol * fabs( b );
}

static void hb_nd_close( HB_BOOL fAll )
{
   PHB_NDARRAY pA, pB;
   double dA, dB;
   HB_BOOL fShape;

   if( hb_nd_closeArgs( &pA, &pB, &dA, &dB, &fShape ) &&
       ( HB_ISNIL( 3 ) || HB_ISNUM( 3 ) ) && ( HB_ISNIL( 4 ) || HB_ISNUM( 4 ) ) )
   {
      double rtol = HB_ISNUM( 3 ) ? hb_parnd( 3 ) : 1e-5;
      double atol = HB_ISNUM( 4 ) ? hb_parnd( 4 ) : 1e-8;
      PHB_NDARRAY pS = pA ? pA : pB;
      HB_SIZE i;

      if( ! fShape )
      {
         if( fAll )
            hb_retl( HB_FALSE );
         else
            hb_nd_errShape();
         return;
      }
      if( fAll )
      {
         for( i = 0; i < pS->nSize; ++i )
            if( ! hb_nd_isClose( pA ? pA->pData[ i ] : dA, pB ? pB->pData[ i ] : dB, rtol, atol ) )
               break;
         hb_retl( i == pS->nSize );
      }
      else
      {
         PHB_ITEM pItem;
         PHB_NDARRAY pRes = hb_nd_new( pS->iDim, pS->shape, HB_FALSE, &pItem );

         for( i = 0; i < pS->nSize; ++i )
            pRes->pData[ i ] = hb_nd_isClose( pA ? pA->pData[ i ] : dA,
                                              pB ? pB->pData[ i ] : dB, rtol, atol ) ? 1 : 0;
         hb_itemReturnRelease( pItem );
      }
   }
   else
      hb_nd_errArg();
}

/* nd_IsClose( <pA>|<nA>, <pB>|<nB> [, <nRTol>=1e-5] [, <nATol>=1e-8] ) -> <pND of 0/1>
 * |a - b| <= atol + rtol * |b| element-wise (NaN is never close) */
HB_FUNC( ND_ISCLOSE )  { hb_nd_close( HB_FALSE ); }
/* nd_AllClose( <pA>|<nA>, <pB>|<nB> [, <nRTol>=1e-5] [, <nATol>=1e-8] ) -> <lAllClose>
 * .F. also for different shapes */
HB_FUNC( ND_ALLCLOSE ) { hb_nd_close( HB_TRUE ); }

/* nd_ArrayEqual( <pA>, <pB> ) -> <lEqual>  same shape and all elements equal */
HB_FUNC( ND_ARRAYEQUAL )
{
   PHB_NDARRAY pA, pB;
   double dA, dB;
   HB_BOOL fShape;

   if( hb_nd_closeArgs( &pA, &pB, &dA, &dB, &fShape ) && pA && pB )
   {
      HB_SIZE i = 0;

      if( fShape )
         for( i = 0; i < pA->nSize; ++i )
            if( !( pA->pData[ i ] == pB->pData[ i ] ) )
               break;
      hb_retl( fShape && i == pA->nSize );
   }
   else
      hb_nd_errArg();
}
