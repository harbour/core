/*
 * hbnumpy - statistics and sorting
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
 * Axis conventions (1-based, negative counts from the end):
 *    nd_Sort(), nd_ArgSort(), nd_Diff()      - default: last axis
 *    nd_CumSum(), nd_CumProd(), nd_Median(),
 *    nd_Percentile(), nd_Quantile(), nd_Ptp() - default: whole (flattened) array
 * NaN values are sorted to the end; median/percentile of data containing
 * NaN is NaN (like NumPy).
 */

#include <math.h>
#include <string.h>
#include <stdlib.h>

#include "hbapi.h"
#include "hbapiitm.h"
#include "hbapierr.h"

#include "hbndarr.h"

/* ------------------------------------------------------------------ */
/* helpers                                                             */
/* ------------------------------------------------------------------ */

#define HB_ND_ISNAN( d )  ( ( d ) != ( d ) )

/* total order for doubles with NaN greater than everything */
static int hb_nd_cmp( double a, double b )
{
   if( HB_ND_ISNAN( a ) )
      return HB_ND_ISNAN( b ) ? 0 : 1;
   if( HB_ND_ISNAN( b ) )
      return -1;
   return a < b ? -1 : ( a > b ? 1 : 0 );
}

/* ------------------------------------------------------------------ */
/* fast sorting / selection of doubles                                 */
/* ------------------------------------------------------------------ */

#define HB_ND_INSERTION_MAX  16

/* move NaN values to the end, returns count of non-NaN (order of the
 * non-NaN part is not preserved - fine for unstable sort/select) */
static HB_SIZE hb_nd_nanToEnd( double * a, HB_SIZE n )
{
   HB_SIZE i = 0;

   while( i < n )
   {
      if( HB_ND_ISNAN( a[ i ] ) )
      {
         double t = a[ --n ];
         a[ n ] = a[ i ];
         a[ i ] = t;
      }
      else
         ++i;
   }
   return n;
}

static void hb_nd_insertionSort( double * a, HB_SIZE n )
{
   HB_SIZE i, j;

   for( i = 1; i < n; ++i )
   {
      double v = a[ i ];

      for( j = i; j > 0 && a[ j - 1 ] > v; --j )
         a[ j ] = a[ j - 1 ];
      a[ j ] = v;
   }
}

static void hb_nd_heapSort( double * a, HB_SIZE n )
{
   HB_SIZE i, nEnd;

   if( n < 2 )
      return;
   for( i = n / 2; i-- > 0; )
   {
      /* sift down from i in heap of size n */
      HB_SIZE r = i;
      double v = a[ r ];

      for( ;; )
      {
         HB_SIZE c = 2 * r + 1;
         if( c >= n )
            break;
         if( c + 1 < n && a[ c + 1 ] > a[ c ] )
            ++c;
         if( !( a[ c ] > v ) )
            break;
         a[ r ] = a[ c ];
         r = c;
      }
      a[ r ] = v;
   }
   for( nEnd = n - 1; nEnd > 0; --nEnd )
   {
      double v = a[ nEnd ];
      HB_SIZE r = 0;

      a[ nEnd ] = a[ 0 ];
      for( ;; )
      {
         HB_SIZE c = 2 * r + 1;
         if( c >= nEnd )
            break;
         if( c + 1 < nEnd && a[ c + 1 ] > a[ c ] )
            ++c;
         if( !( a[ c ] > v ) )
            break;
         a[ r ] = a[ c ];
         r = c;
      }
      a[ r ] = v;
   }
}

/* median of three into a[0] <= a[mid] <= a[n-1], returns pivot value;
 * then Hoare partition, returns split j: [0..j] <= pivot <= [j+1..n-1] */
static HB_SIZE hb_nd_partition( double * a, HB_SIZE n )
{
   HB_SIZE mid = n / 2, i, j;
   double t, p;

   if( a[ mid ] < a[ 0 ] ) { t = a[ mid ]; a[ mid ] = a[ 0 ]; a[ 0 ] = t; }
   if( a[ n - 1 ] < a[ 0 ] ) { t = a[ n - 1 ]; a[ n - 1 ] = a[ 0 ]; a[ 0 ] = t; }
   if( a[ n - 1 ] < a[ mid ] ) { t = a[ n - 1 ]; a[ n - 1 ] = a[ mid ]; a[ mid ] = t; }
   p = a[ mid ];

   i = 0;
   j = n - 1;
   for( ;; )
   {
      while( a[ i ] < p )
         ++i;
      while( a[ j ] > p )
         --j;
      if( i >= j )
         return j;
      t = a[ i ];
      a[ i ] = a[ j ];
      a[ j ] = t;
      ++i;
      --j;
   }
}

/* introsort: quicksort + insertion sort + heapsort fallback (no NaN!) */
static void hb_nd_introSort( double * a, HB_SIZE n, int iDepth )
{
   while( n > HB_ND_INSERTION_MAX )
   {
      HB_SIZE j;

      if( iDepth-- == 0 )
      {
         hb_nd_heapSort( a, n );
         return;
      }
      j = hb_nd_partition( a, n ) + 1;   /* left part size */
      /* recurse into smaller part, loop on bigger one */
      if( j < n - j )
      {
         hb_nd_introSort( a, j, iDepth );
         a += j;
         n -= j;
      }
      else
      {
         hb_nd_introSort( a + j, n - j, iDepth );
         n = j;
      }
   }
   hb_nd_insertionSort( a, n );
}

static int hb_nd_depthLimit( HB_SIZE n )
{
   int iDepth = 0;

   while( n > 1 )
   {
      n >>= 1;
      ++iDepth;
   }
   return iDepth * 2 + 2;
}

/* sort ascending, NaN last */
static void hb_nd_sortD( double * a, HB_SIZE n )
{
   HB_SIZE m = hb_nd_nanToEnd( a, n );

   hb_nd_introSort( a, m, hb_nd_depthLimit( m ) );
}

/* k-th smallest (0-based) of NaN free data, reorders a so that
 * a[0..k-1] <= a[k] <= a[k+1..n-1] (quickselect, introsort fallback) */
static double hb_nd_select( double * a, HB_SIZE n, HB_SIZE k )
{
   int iDepth = hb_nd_depthLimit( n );

   while( n > HB_ND_INSERTION_MAX )
   {
      HB_SIZE j;

      if( iDepth-- == 0 )
      {
         hb_nd_heapSort( a, n );
         return a[ k ];
      }
      j = hb_nd_partition( a, n ) + 1;
      if( k < j )
         n = j;
      else
      {
         a += j;
         n -= j;
         k -= j;
      }
   }
   hb_nd_insertionSort( a, n );
   return a[ k ];
}

/* stable sort of ( value, position ) pairs, NaN last */
typedef struct
{
   double  v;
   HB_SIZE i;
}
HB_ND_VI;

static void hb_nd_insertionSortVI( HB_ND_VI * a, HB_SIZE n )
{
   HB_SIZE i, j;

   for( i = 1; i < n; ++i )
   {
      HB_ND_VI x = a[ i ];

      for( j = i; j > 0 && a[ j - 1 ].v > x.v; --j )
         a[ j ] = a[ j - 1 ];
      a[ j ] = x;
   }
}

/* bottom-up merge sort: insertion sorted runs + merging (stable) */
static void hb_nd_mergeSortVI( HB_ND_VI * a, HB_ND_VI * tmp, HB_SIZE n )
{
   HB_SIZE nWidth, i;
   HB_ND_VI * src = a, * dst = tmp, * t;

   for( i = 0; i < n; i += HB_ND_INSERTION_MAX )
      hb_nd_insertionSortVI( a + i, HB_MIN( HB_ND_INSERTION_MAX, n - i ) );

   for( nWidth = HB_ND_INSERTION_MAX; nWidth < n; nWidth *= 2 )
   {
      for( i = 0; i < n; i += 2 * nWidth )
      {
         HB_SIZE lo = i, mid = HB_MIN( i + nWidth, n ), hi = HB_MIN( i + 2 * nWidth, n );
         HB_SIZE l = lo, r = mid, k = lo;

         while( l < mid && r < hi )
            dst[ k++ ] = src[ r ].v < src[ l ].v ? src[ r++ ] : src[ l++ ];
         while( l < mid )
            dst[ k++ ] = src[ l++ ];
         while( r < hi )
            dst[ k++ ] = src[ r++ ];
      }
      t = src;
      src = dst;
      dst = t;
   }
   if( src != a )
      memcpy( a, src, n * sizeof( HB_ND_VI ) );
}

/* stable argsort into idx (0-based), NaN positions last in original order */
static void hb_nd_argSortD( const double * v, HB_SIZE n, HB_ND_VI * pv, HB_ND_VI * tmp, HB_SIZE * idx )
{
   HB_SIZE i, m = 0, nNaN = 0;

   for( i = 0; i < n; ++i )
      if( ! HB_ND_ISNAN( v[ i ] ) )
      {
         pv[ m ].v = v[ i ];
         pv[ m++ ].i = i;
      }
   hb_nd_mergeSortVI( pv, tmp, m );
   for( i = 0; i < m; ++i )
      idx[ i ] = pv[ i ].i;
   for( i = 0; i < n; ++i )
      if( HB_ND_ISNAN( v[ i ] ) )
         idx[ m + nNaN++ ] = i;
}

/* resolve axis parameter: NIL -> iDefault (0 = whole array), 1-based,
 * negative from end; returns 0-based axis, -1 for whole array, -2 on error */
static int hb_nd_parAxis( int iParam, const HB_NDARRAY * pArr, int iDefault )
{
   int iAxis;

   if( HB_ISNIL( iParam ) )
      iAxis = iDefault;
   else if( HB_ISNUM( iParam ) )
   {
      iAxis = hb_parni( iParam );
      if( iAxis == 0 )
         return -2;
   }
   else
      return -2;

   if( iAxis == 0 )
      return -1;
   if( iAxis < 0 )
      iAxis += pArr->iDim + 1;
   if( iAxis < 1 || iAxis > pArr->iDim )
      return -2;
   return iAxis - 1;
}

/* split array around axis into outer x len x inner */
static void hb_nd_lanes( const HB_NDARRAY * pArr, int iAxis,
                         HB_SIZE * pnOuter, HB_SIZE * pnLen, HB_SIZE * pnInner )
{
   HB_SIZE nOuter = 1, nInner = 1;
   int i;

   for( i = 0; i < pArr->iDim; ++i )
   {
      if( i < iAxis )
         nOuter *= pArr->shape[ i ];
      else if( i > iAxis )
         nInner *= pArr->shape[ i ];
   }
   *pnOuter = nOuter;
   *pnLen = pArr->shape[ iAxis ];
   *pnInner = nInner;
}

static PHB_ITEM hb_nd_pair( PHB_ITEM p1, PHB_ITEM p2 )
{
   PHB_ITEM pRet = hb_itemArrayNew( 2 );

   hb_arraySetForward( pRet, 1, p1 );
   hb_arraySetForward( pRet, 2, p2 );
   hb_itemRelease( p1 );
   hb_itemRelease( p2 );
   return pRet;
}

/* ------------------------------------------------------------------ */
/* sorting                                                             */
/* ------------------------------------------------------------------ */

/* nd_Sort( <pND> [, <nAxis>=-1] ) -> <pND>  sorted copy along axis */
HB_FUNC( ND_SORT )
{
   PHB_NDARRAY pArr = hb_nd_param( 1 );
   int iAxis = pArr ? hb_nd_parAxis( 2, pArr, -1 ) : -2;

   if( iAxis >= 0 )
   {
      HB_SIZE nOuter, nLen, nInner, o, in, i;
      PHB_ITEM pItem;
      PHB_NDARRAY pRes = hb_nd_new( pArr->iDim, pArr->shape, HB_FALSE, &pItem );

      memcpy( pRes->pData, pArr->pData, pArr->nSize * sizeof( double ) );
      hb_nd_lanes( pArr, iAxis, &nOuter, &nLen, &nInner );
      if( nInner == 1 )
      {
         for( o = 0; o < nOuter; ++o )
            hb_nd_sortD( pRes->pData + o * nLen, nLen );
      }
      else if( nLen > 1 )
      {
         double * lane = ( double * ) hb_xgrab( nLen * sizeof( double ) );

         for( o = 0; o < nOuter; ++o )
            for( in = 0; in < nInner; ++in )
            {
               double * base = pRes->pData + o * nLen * nInner + in;

               for( i = 0; i < nLen; ++i )
                  lane[ i ] = base[ i * nInner ];
               hb_nd_sortD( lane, nLen );
               for( i = 0; i < nLen; ++i )
                  base[ i * nInner ] = lane[ i ];
            }
         hb_xfree( lane );
      }
      hb_itemReturnRelease( pItem );
   }
   else
      hb_nd_errArg();
}

/* nd_ArgSort( <pND> [, <nAxis>=-1] ) -> <pND>  1-based positions that sort
 * the array along axis (stable: equal values keep their order) */
HB_FUNC( ND_ARGSORT )
{
   PHB_NDARRAY pArr = hb_nd_param( 1 );
   int iAxis = pArr ? hb_nd_parAxis( 2, pArr, -1 ) : -2;

   if( iAxis >= 0 )
   {
      HB_SIZE nOuter, nLen, nInner, o, in, i;
      PHB_ITEM pItem;
      PHB_NDARRAY pRes = hb_nd_new( pArr->iDim, pArr->shape, HB_FALSE, &pItem );

      hb_nd_lanes( pArr, iAxis, &nOuter, &nLen, &nInner );
      if( nLen )
      {
         double * lane = ( double * ) hb_xgrab( nLen * sizeof( double ) );
         HB_SIZE * idx = ( HB_SIZE * ) hb_xgrab( nLen * sizeof( HB_SIZE ) );
         HB_ND_VI * pv = ( HB_ND_VI * ) hb_xgrab( nLen * sizeof( HB_ND_VI ) );
         HB_ND_VI * tmp = ( HB_ND_VI * ) hb_xgrab( nLen * sizeof( HB_ND_VI ) );

         for( o = 0; o < nOuter; ++o )
            for( in = 0; in < nInner; ++in )
            {
               HB_SIZE nBase = o * nLen * nInner + in;

               for( i = 0; i < nLen; ++i )
                  lane[ i ] = pArr->pData[ nBase + i * nInner ];
               hb_nd_argSortD( lane, nLen, pv, tmp, idx );
               for( i = 0; i < nLen; ++i )
                  pRes->pData[ nBase + i * nInner ] = ( double ) ( idx[ i ] + 1 );
            }
         hb_xfree( tmp );
         hb_xfree( pv );
         hb_xfree( idx );
         hb_xfree( lane );
      }
      hb_itemReturnRelease( pItem );
   }
   else
      hb_nd_errArg();
}

/* nd_Take( <pND>, <pIndexes>|<aIndexes> ) -> <pND>
 * elements of flattened array at 1-based positions (e.g. from nd_ArgSort()) */
HB_FUNC( ND_TAKE )
{
   PHB_NDARRAY pArr = hb_nd_param( 1 );
   PHB_NDARRAY pIdx = hb_nd_param( 2 );
   PHB_ITEM pAIdx = hb_param( 2, HB_IT_ARRAY );

   if( pArr && ( pIdx || pAIdx ) )
   {
      HB_SIZE n = pIdx ? pIdx->nSize : hb_arrayLen( pAIdx ), i;
      PHB_ITEM pItem;
      PHB_NDARRAY pRes = pIdx ? hb_nd_new( pIdx->iDim, pIdx->shape, HB_FALSE, &pItem ) :
                                hb_nd_new1( n, HB_FALSE, &pItem );

      for( i = 0; i < n; ++i )
      {
         HB_ISIZ nPos = pIdx ? ( HB_ISIZ ) pIdx->pData[ i ] : hb_arrayGetNS( pAIdx, i + 1 );

         if( nPos < 0 )
            nPos += ( HB_ISIZ ) pArr->nSize + 1;
         if( nPos < 1 || ( HB_SIZE ) nPos > pArr->nSize )
         {
            hb_itemRelease( pItem );
            hb_errRT_BASE( EG_BOUND, 1132, NULL, HB_ERR_FUNCNAME, HB_ERR_ARGS_BASEPARAMS );
            return;
         }
         pRes->pData[ i ] = pArr->pData[ nPos - 1 ];
      }
      hb_itemReturnRelease( pItem );
   }
   else
      hb_nd_errArg();
}

/* nd_SearchSorted( <pSorted1D>, <nValue>|<pValues> [, <cSide>="left"] )
 *    -> <nPos>|<pPositions>
 * 1-based position where value should be inserted to keep order;
 * "left" = before equal values, "right" = after them */
HB_FUNC( ND_SEARCHSORTED )
{
   PHB_NDARRAY pArr = hb_nd_param( 1 );
   PHB_NDARRAY pVal = hb_nd_param( 2 );
   const char * szSide = hb_parc( 3 );
   HB_BOOL fRight = szSide && hb_stricmp( szSide, "right" ) == 0;

   if( pArr && pArr->iDim == 1 && ( pVal || HB_ISNUM( 2 ) ) &&
       ( HB_ISNIL( 3 ) || fRight || ( szSide && hb_stricmp( szSide, "left" ) == 0 ) ) )
   {
      HB_SIZE nCount = pVal ? pVal->nSize : 1, i;
      PHB_ITEM pItem = NULL;
      PHB_NDARRAY pRes = pVal ? hb_nd_new( pVal->iDim, pVal->shape, HB_FALSE, &pItem ) : NULL;
      double dPos = 0;

      for( i = 0; i < nCount; ++i )
      {
         double v = pVal ? pVal->pData[ i ] : hb_parnd( 2 );
         HB_SIZE lo = 0, hi = pArr->nSize;

         while( lo < hi )
         {
            HB_SIZE mid = lo + ( hi - lo ) / 2;
            int c = hb_nd_cmp( pArr->pData[ mid ], v );

            if( fRight ? c <= 0 : c < 0 )
               lo = mid + 1;
            else
               hi = mid;
         }
         dPos = ( double ) ( lo + 1 );
         if( pRes )
            pRes->pData[ i ] = dPos;
      }
      if( pItem )
         hb_itemReturnRelease( pItem );
      else
         hb_retns( ( HB_ISIZ ) dPos );
   }
   else
      hb_nd_errArg();
}

/* nd_Unique( <pND> [, <lCounts>=.F.] ) -> <pSortedUnique1D> | { <pUnique>, <pCounts> }
 * all NaN values are counted as one value */
HB_FUNC( ND_UNIQUE )
{
   PHB_NDARRAY pArr = hb_nd_param( 1 );

   if( pArr && ( HB_ISNIL( 2 ) || HB_ISLOG( 2 ) ) )
   {
      HB_BOOL fCounts = hb_parl( 2 );
      HB_SIZE n = pArr->nSize, i, nUniq = 0;
      double * s = ( double * ) hb_xgrab( ( n ? n : 1 ) * sizeof( double ) );
      HB_SIZE * cnt = ( HB_SIZE * ) hb_xgrab( ( n ? n : 1 ) * sizeof( HB_SIZE ) );
      PHB_ITEM pU, pC;
      PHB_NDARRAY aU, aC;

      memcpy( s, pArr->pData, n * sizeof( double ) );
      hb_nd_sortD( s, n );
      for( i = 0; i < n; ++i )
      {
         if( nUniq > 0 && hb_nd_cmp( s[ i ], s[ nUniq - 1 ] ) == 0 )
            ++cnt[ nUniq - 1 ];
         else
         {
            s[ nUniq ] = s[ i ];
            cnt[ nUniq++ ] = 1;
         }
      }
      aU = hb_nd_new1( nUniq, HB_FALSE, &pU );
      memcpy( aU->pData, s, nUniq * sizeof( double ) );
      if( fCounts )
      {
         aC = hb_nd_new1( nUniq, HB_FALSE, &pC );
         for( i = 0; i < nUniq; ++i )
            aC->pData[ i ] = ( double ) cnt[ i ];
         hb_itemReturnRelease( hb_nd_pair( pU, pC ) );
      }
      else
         hb_itemReturnRelease( pU );
      hb_xfree( cnt );
      hb_xfree( s );
   }
   else
      hb_nd_errArg();
}

/* ------------------------------------------------------------------ */
/* cumulative operations and differences                               */
/* ------------------------------------------------------------------ */

static void hb_nd_cumulative( HB_BOOL fProd, HB_BOOL fNan )
{
   PHB_NDARRAY pArr = hb_nd_param( 1 );
   int iAxis = pArr ? hb_nd_parAxis( 2, pArr, 0 ) : -2;

   if( iAxis >= -1 )
   {
      HB_SIZE nOuter, nLen, nInner, o, in, i;
      PHB_ITEM pItem;
      PHB_NDARRAY pRes;

      if( iAxis == -1 )   /* flattened */
      {
         pRes = hb_nd_new1( pArr->nSize, HB_FALSE, &pItem );
         nOuter = nInner = 1;
         nLen = pArr->nSize;
      }
      else
      {
         pRes = hb_nd_new( pArr->iDim, pArr->shape, HB_FALSE, &pItem );
         hb_nd_lanes( pArr, iAxis, &nOuter, &nLen, &nInner );
      }
      for( o = 0; o < nOuter; ++o )
         for( in = 0; in < nInner; ++in )
         {
            HB_SIZE nBase = o * nLen * nInner + in;
            double d = fProd ? 1 : 0;

            for( i = 0; i < nLen; ++i )
            {
               double v = pArr->pData[ nBase + i * nInner ];
               if( fNan && v != v )
                  v = fProd ? 1 : 0;
               d = fProd ? d * v : d + v;
               pRes->pData[ nBase + i * nInner ] = d;
            }
         }
      hb_itemReturnRelease( pItem );
   }
   else
      hb_nd_errArg();
}

/* nd_CumSum( <pND> [, <nAxis>] ) -> <pND>  (no axis: flattened 1D result) */
HB_FUNC( ND_CUMSUM )  { hb_nd_cumulative( HB_FALSE, HB_FALSE ); }
/* nd_CumProd( <pND> [, <nAxis>] ) -> <pND> */
HB_FUNC( ND_CUMPROD ) { hb_nd_cumulative( HB_TRUE, HB_FALSE ); }
/* NaN treated as 0 (sum) / 1 (product) */
HB_FUNC( ND_NANCUMSUM )  { hb_nd_cumulative( HB_FALSE, HB_TRUE ); }
HB_FUNC( ND_NANCUMPROD ) { hb_nd_cumulative( HB_TRUE, HB_TRUE ); }

/* nd_Diff( <pND> [, <nTimes>=1] [, <nAxis>=-1] ) -> <pND>
 * differences a[i+1] - a[i], applied nTimes, axis shrinks by nTimes */
HB_FUNC( ND_DIFF )
{
   PHB_NDARRAY pArr = hb_nd_param( 1 );
   int iAxis = pArr ? hb_nd_parAxis( 3, pArr, -1 ) : -2;

   if( iAxis >= 0 && ( HB_ISNIL( 2 ) || ( HB_ISNUM( 2 ) && hb_parns( 2 ) >= 0 ) ) )
   {
      HB_SIZE nTimes = HB_ISNUM( 2 ) ? ( HB_SIZE ) hb_parns( 2 ) : 1;
      HB_SIZE nOuter, nLen, nInner, o, in, i, t, nNew;
      HB_SIZE shape[ HB_ND_MAXDIM ];
      PHB_ITEM pItem;
      PHB_NDARRAY pRes;
      double * lane;

      hb_nd_lanes( pArr, iAxis, &nOuter, &nLen, &nInner );
      nNew = nLen > nTimes ? nLen - nTimes : 0;
      memcpy( shape, pArr->shape, sizeof( shape ) );
      shape[ iAxis ] = nNew;
      pRes = hb_nd_new( pArr->iDim, shape, HB_FALSE, &pItem );
      lane = ( double * ) hb_xgrab( ( nLen ? nLen : 1 ) * sizeof( double ) );

      for( o = 0; o < nOuter; ++o )
         for( in = 0; in < nInner; ++in )
         {
            for( i = 0; i < nLen; ++i )
               lane[ i ] = pArr->pData[ o * nLen * nInner + in + i * nInner ];
            for( t = 0; t < nTimes && t < nLen; ++t )
               for( i = 0; i + 1 < nLen - t; ++i )
                  lane[ i ] = lane[ i + 1 ] - lane[ i ];
            for( i = 0; i < nNew; ++i )
               pRes->pData[ o * nNew * nInner + in + i * nInner ] = lane[ i ];
         }
      hb_xfree( lane );
      hb_itemReturnRelease( pItem );
   }
   else
      hb_nd_errArg();
}

/* ------------------------------------------------------------------ */
/* order statistics: median, percentile, quantile, peak to peak        */
/* ------------------------------------------------------------------ */

/* q in 0..1, linear interpolation (NumPy default method) on sorted data */
static double hb_nd_quantileSorted( const double * s, HB_SIZE n, double q )
{
   double dPos, dFrac;
   HB_SIZE lo;

   if( n == 0 )
      return HB_ND_NAN;
   if( HB_ND_ISNAN( s[ n - 1 ] ) )    /* NaN sorted last */
      return HB_ND_NAN;
   dPos = q * ( double ) ( n - 1 );
   lo = ( HB_SIZE ) floor( dPos );
   if( lo >= n - 1 )
      return s[ n - 1 ];
   dFrac = dPos - ( double ) lo;
   return s[ lo ] + dFrac * ( s[ lo + 1 ] - s[ lo ] );
}

/* quantiles of one unsorted lane (reordered in place) into out[k * nStep];
 * few q -> quickselect O(n), many q -> full sort */
static void hb_nd_quantileLane( double * a, HB_SIZE n, const double * q, HB_SIZE nQ,
                                double * out, HB_SIZE nStep, HB_BOOL fNan )
{
   HB_SIZE k, m = hb_nd_nanToEnd( a, n );

   if( fNan )     /* ignore NaN values */
      n = m;

   if( n == 0 || m < n )
   {
      for( k = 0; k < nQ; ++k )
         out[ k * nStep ] = HB_ND_NAN;
      return;
   }
   if( nQ > 4 )
   {
      hb_nd_introSort( a, n, hb_nd_depthLimit( n ) );
      for( k = 0; k < nQ; ++k )
         out[ k * nStep ] = hb_nd_quantileSorted( a, n, q[ k ] );
      return;
   }
   for( k = 0; k < nQ; ++k )
   {
      double dPos = q[ k ] * ( double ) ( n - 1 ), dFrac, dLo, dHi;
      HB_SIZE lo = ( HB_SIZE ) floor( dPos ), i;

      if( lo >= n - 1 )
         lo = n - 1;
      dLo = hb_nd_select( a, n, lo );
      dFrac = dPos - ( double ) lo;
      if( dFrac > 0 && lo + 1 < n )
      {
         /* next order statistic = minimum of the right part */
         dHi = a[ lo + 1 ];
         for( i = lo + 2; i < n; ++i )
            if( a[ i ] < dHi )
               dHi = a[ i ];
         out[ k * nStep ] = dLo + dFrac * ( dHi - dLo );
      }
      else
         out[ k * nStep ] = dLo;
   }
}

/* collect q values: number or array/ND of numbers, scaled by dScale
 * (100 for percentile); returns count, 0 on error; *pfScalar for number */
static HB_SIZE hb_nd_parQ( int iParam, double dScale, double ** ppQ, HB_BOOL * pfScalar )
{
   PHB_NDARRAY pQ = hb_nd_param( iParam );
   PHB_ITEM pAQ = hb_param( iParam, HB_IT_ARRAY );
   HB_SIZE n, i;
   double * q;

   *pfScalar = HB_ISNUM( iParam );
   if( *pfScalar )
      n = 1;
   else if( pQ )
      n = pQ->nSize;
   else if( pAQ )
      n = hb_arrayLen( pAQ );
   else
      return 0;
   if( n == 0 )
      return 0;

   q = ( double * ) hb_xgrab( n * sizeof( double ) );
   for( i = 0; i < n; ++i )
   {
      double d;

      if( *pfScalar )
         d = hb_parnd( iParam );
      else if( pQ )
         d = pQ->pData[ i ];
      else
      {
         if( ! ( hb_arrayGetType( pAQ, i + 1 ) & HB_IT_NUMERIC ) )
         {
            hb_xfree( q );
            return 0;
         }
         d = hb_arrayGetND( pAQ, i + 1 );
      }
      d /= dScale;
      if( d < 0 || d > 1 || HB_ND_ISNAN( d ) )
      {
         hb_xfree( q );
         return 0;
      }
      q[ i ] = d;
   }
   *ppQ = q;
   return n;
}

/* generic quantile: ( <pND>, <xQ>, [<nAxis>] ) with q scaled by dScale.
 * whole array: number for scalar q, 1D ND for many q;
 * along axis: axis removed, for many q a leading axis of len(q) is added */
static void hb_nd_quantile( int iArrParam, int iQParam, int iAxisParam, double dScale,
                            double dFixedQ, HB_BOOL fNan )
{
   PHB_NDARRAY pArr = hb_nd_param( iArrParam );
   int iAxis = pArr ? hb_nd_parAxis( iAxisParam, pArr, 0 ) : -2;
   double * q = NULL;
   HB_BOOL fScalar = HB_TRUE;
   HB_SIZE nQ;

   if( iQParam )
      nQ = hb_nd_parQ( iQParam, dScale, &q, &fScalar );
   else
   {
      q = ( double * ) hb_xgrab( sizeof( double ) );
      q[ 0 ] = dFixedQ;
      nQ = 1;
   }

   if( iAxis >= -1 && nQ )
   {
      HB_SIZE nOuter, nLen, nInner, o, in, i;
      double * lane;

      if( iAxis == -1 )
      {
         nOuter = nInner = 1;
         nLen = pArr->nSize;
      }
      else
         hb_nd_lanes( pArr, iAxis, &nOuter, &nLen, &nInner );

      lane = ( double * ) hb_xgrab( ( nLen ? nLen : 1 ) * sizeof( double ) );

      if( iAxis == -1 )
      {
         memcpy( lane, pArr->pData, nLen * sizeof( double ) );
         if( fScalar )
         {
            double d;

            hb_nd_quantileLane( lane, nLen, q, 1, &d, 1, fNan );

            if( HB_ND_ISNAN( d ) && nLen == 0 )
               hb_ret();               /* undefined for empty input */
            else
               hb_retnd( d );
         }
         else
         {
            PHB_ITEM pItem;
            PHB_NDARRAY pRes = hb_nd_new1( nQ, HB_FALSE, &pItem );

            hb_nd_quantileLane( lane, nLen, q, nQ, pRes->pData, 1, fNan );
            hb_itemReturnRelease( pItem );
         }
      }
      else
      {
         HB_SIZE shape[ HB_ND_MAXDIM ], nPer = nOuter * nInner;
         int j = 0, iDim;
         PHB_ITEM pItem;
         PHB_NDARRAY pRes;

         if( ! fScalar )
            shape[ j++ ] = nQ;
         for( iDim = 0; iDim < pArr->iDim; ++iDim )
            if( iDim != iAxis )
               shape[ j++ ] = pArr->shape[ iDim ];

         if( j == 0 )   /* 1D input, scalar q along its only axis */
         {
            double d;

            memcpy( lane, pArr->pData, nLen * sizeof( double ) );
            hb_nd_quantileLane( lane, nLen, q, 1, &d, 1, fNan );
            hb_retnd( d );
         }
         else
         {
            pRes = hb_nd_new( j, shape, HB_FALSE, &pItem );
            for( o = 0; o < nOuter; ++o )
               for( in = 0; in < nInner; ++in )
               {
                  for( i = 0; i < nLen; ++i )
                     lane[ i ] = pArr->pData[ o * nLen * nInner + in + i * nInner ];
                  hb_nd_quantileLane( lane, nLen, q, nQ,
                                      pRes->pData + o * nInner + in, nPer, fNan );
               }
            hb_itemReturnRelease( pItem );
         }
      }
      hb_xfree( lane );
   }
   else
      hb_nd_errArg();

   if( q )
      hb_xfree( q );
}

/* nd_Median( <pND> [, <nAxis>] ) -> <nMedian> | <pND> */
HB_FUNC( ND_MEDIAN )     { hb_nd_quantile( 1, 0, 2, 1, 0.5, HB_FALSE ); }
/* nd_Percentile( <pND>, <nQ>|<aQ>|<pQ> [, <nAxis>] ) -> ...  q in 0..100 */
HB_FUNC( ND_PERCENTILE ) { hb_nd_quantile( 1, 2, 3, 100, 0, HB_FALSE ); }
/* nd_Quantile( <pND>, <nQ>|<aQ>|<pQ> [, <nAxis>] ) -> ...  q in 0..1 */
HB_FUNC( ND_QUANTILE )   { hb_nd_quantile( 1, 2, 3, 1, 0, HB_FALSE ); }
/* NaN ignoring variants */
HB_FUNC( ND_NANMEDIAN )     { hb_nd_quantile( 1, 0, 2, 1, 0.5, HB_TRUE ); }
HB_FUNC( ND_NANPERCENTILE ) { hb_nd_quantile( 1, 2, 3, 100, 0, HB_TRUE ); }
HB_FUNC( ND_NANQUANTILE )   { hb_nd_quantile( 1, 2, 3, 1, 0, HB_TRUE ); }

/* nd_Ptp( <pND> [, <nAxis>] ) -> <nRange>|<pND>  max - min ("peak to peak") */
HB_FUNC( ND_PTP )
{
   PHB_NDARRAY pArr = hb_nd_param( 1 );
   int iAxis = pArr ? hb_nd_parAxis( 2, pArr, 0 ) : -2;

   if( iAxis >= -1 )
   {
      HB_SIZE nOuter, nLen, nInner, o, in, i;

      if( iAxis == -1 )
      {
         nOuter = nInner = 1;
         nLen = pArr->nSize;
      }
      else
         hb_nd_lanes( pArr, iAxis, &nOuter, &nLen, &nInner );

      if( iAxis == -1 || pArr->iDim == 1 )
      {
         if( nLen )
         {
            double dMin = pArr->pData[ 0 ], dMax = dMin;

            for( i = 1; i < nLen; ++i )
            {
               double v = pArr->pData[ i ];
               if( v < dMin ) dMin = v;
               if( v > dMax ) dMax = v;
            }
            hb_retnd( dMax - dMin );
         }
      }
      else
      {
         HB_SIZE shape[ HB_ND_MAXDIM ];
         int j = 0, d;
         PHB_ITEM pItem;
         PHB_NDARRAY pRes;

         for( d = 0; d < pArr->iDim; ++d )
            if( d != iAxis )
               shape[ j++ ] = pArr->shape[ d ];
         pRes = hb_nd_new( j, shape, HB_FALSE, &pItem );
         for( o = 0; o < nOuter; ++o )
            for( in = 0; in < nInner; ++in )
            {
               const double * base = pArr->pData + o * nLen * nInner + in;
               double dMin, dMax;

               if( nLen == 0 )
               {
                  pRes->pData[ o * nInner + in ] = HB_ND_NAN;
                  continue;
               }
               dMin = dMax = base[ 0 ];
               for( i = 1; i < nLen; ++i )
               {
                  double v = base[ i * nInner ];
                  if( v < dMin ) dMin = v;
                  if( v > dMax ) dMax = v;
               }
               pRes->pData[ o * nInner + in ] = dMax - dMin;
            }
         hb_itemReturnRelease( pItem );
      }
   }
   else
      hb_nd_errArg();
}

/* ------------------------------------------------------------------ */
/* histogram                                                           */
/* ------------------------------------------------------------------ */

/* nd_Histogram( <pND> [, <nBins>=10|<pEdges>] [, { <nMin>, <nMax> }] )
 *    -> { <pCounts>, <pEdges> }
 * bins are [e1,e2), [e2,e3), ... last bin includes right edge;
 * values outside the range (and NaN) are ignored */
HB_FUNC( ND_HISTOGRAM )
{
   PHB_NDARRAY pArr = hb_nd_param( 1 );
   PHB_NDARRAY pEdgesIn = hb_nd_param( 2 );
   PHB_ITEM pRange = hb_param( 3, HB_IT_ARRAY );

   if( pArr && ( HB_ISNIL( 2 ) || ( HB_ISNUM( 2 ) && hb_parns( 2 ) >= 1 ) ||
                 ( pEdgesIn && pEdgesIn->iDim == 1 && pEdgesIn->nSize >= 2 ) ) &&
       ( HB_ISNIL( 3 ) || ( pRange && hb_arrayLen( pRange ) == 2 ) ) )
   {
      HB_SIZE nBins, i;
      PHB_ITEM pC, pE;
      PHB_NDARRAY aC, aE;
      const double * a = pArr->pData;
      double * e;

      if( pEdgesIn )
      {
         nBins = pEdgesIn->nSize - 1;
         aE = hb_nd_new1( nBins + 1, HB_FALSE, &pE );
         memcpy( aE->pData, pEdgesIn->pData, ( nBins + 1 ) * sizeof( double ) );
         for( i = 0; i < nBins; ++i )
            if( !( aE->pData[ i ] <= aE->pData[ i + 1 ] ) )
            {
               hb_itemRelease( pE );
               hb_errRT_BASE_SubstR( EG_ARG, 3012, "bin edges must increase", HB_ERR_FUNCNAME, HB_ERR_ARGS_BASEPARAMS );
               return;
            }
      }
      else
      {
         double dLo, dHi;

         nBins = HB_ISNUM( 2 ) ? ( HB_SIZE ) hb_parns( 2 ) : 10;
         if( pRange )
         {
            dLo = hb_arrayGetND( pRange, 1 );
            dHi = hb_arrayGetND( pRange, 2 );
         }
         else
         {
            HB_BOOL fFirst = HB_TRUE;

            dLo = dHi = 0;
            for( i = 0; i < pArr->nSize; ++i )
            {
               if( HB_ND_ISNAN( a[ i ] ) )
                  continue;
               if( fFirst || a[ i ] < dLo ) dLo = a[ i ];
               if( fFirst || a[ i ] > dHi ) dHi = a[ i ];
               fFirst = HB_FALSE;
            }
         }
         if( dLo > dHi )
         {
            hb_nd_errArg();
            return;
         }
         if( dLo == dHi )    /* NumPy: widen degenerate range */
         {
            dLo -= 0.5;
            dHi += 0.5;
         }
         aE = hb_nd_new1( nBins + 1, HB_FALSE, &pE );
         for( i = 0; i <= nBins; ++i )
            aE->pData[ i ] = dLo + ( dHi - dLo ) * ( double ) i / ( double ) nBins;
         aE->pData[ nBins ] = dHi;
      }
      e = aE->pData;

      aC = hb_nd_new1( nBins, HB_TRUE, &pC );
      for( i = 0; i < pArr->nSize; ++i )
      {
         double v = a[ i ];
         HB_SIZE lo, hi;

         if( HB_ND_ISNAN( v ) || v < e[ 0 ] || v > e[ nBins ] )
            continue;
         if( v == e[ nBins ] )
         {
            aC->pData[ nBins - 1 ] += 1;
            continue;
         }
         /* binary search: last edge <= v */
         lo = 0;
         hi = nBins;
         while( hi - lo > 1 )
         {
            HB_SIZE mid = ( lo + hi ) / 2;
            if( e[ mid ] <= v )
               lo = mid;
            else
               hi = mid;
         }
         aC->pData[ lo ] += 1;
      }
      hb_itemReturnRelease( hb_nd_pair( pC, pE ) );
   }
   else
      hb_nd_errArg();
}

/* nd_Digitize( <pND>, <pEdges> ) -> <pND>  bin number for each value:
 * 1-based i such that edges[i-1] <= x < edges[i]; 1 below first edge,
 * len(edges)+1 at or above the last (NumPy digitize, shifted to 1-based) */
HB_FUNC( ND_DIGITIZE )
{
   PHB_NDARRAY pArr = hb_nd_param( 1 );
   PHB_NDARRAY pE = hb_nd_param( 2 );

   if( pArr && pE && pE->iDim == 1 )
   {
      HB_SIZE i;
      PHB_ITEM pItem;
      PHB_NDARRAY pRes = hb_nd_new( pArr->iDim, pArr->shape, HB_FALSE, &pItem );

      for( i = 0; i < pArr->nSize; ++i )
      {
         double v = pArr->pData[ i ];
         HB_SIZE lo = 0, hi = pE->nSize;

         /* count of edges <= v */
         while( lo < hi )
         {
            HB_SIZE mid = lo + ( hi - lo ) / 2;
            if( hb_nd_cmp( pE->pData[ mid ], v ) <= 0 )
               lo = mid + 1;
            else
               hi = mid;
         }
         pRes->pData[ i ] = ( double ) ( lo + 1 );
      }
      hb_itemReturnRelease( pItem );
   }
   else
      hb_nd_errArg();
}

/* nd_Bincount( <pND> [, <nMinLength>] ) -> <pND>
 * counts of each non-negative integer value: result[v+1] = count of v */
HB_FUNC( ND_BINCOUNT )
{
   PHB_NDARRAY pArr = hb_nd_param( 1 );

   if( pArr && ( HB_ISNIL( 2 ) || ( HB_ISNUM( 2 ) && hb_parns( 2 ) >= 0 ) ) )
   {
      HB_SIZE i, nLen = HB_ISNUM( 2 ) ? ( HB_SIZE ) hb_parns( 2 ) : 0;
      PHB_ITEM pItem;
      PHB_NDARRAY pRes;

      for( i = 0; i < pArr->nSize; ++i )
      {
         double v = pArr->pData[ i ];
         if( !( v >= 0 ) || v != floor( v ) )
         {
            hb_errRT_BASE_SubstR( EG_ARG, 3012, "values must be non-negative integers", HB_ERR_FUNCNAME, HB_ERR_ARGS_BASEPARAMS );
            return;
         }
         if( ( HB_SIZE ) v + 1 > nLen )
            nLen = ( HB_SIZE ) v + 1;
      }
      pRes = hb_nd_new1( nLen, HB_TRUE, &pItem );
      for( i = 0; i < pArr->nSize; ++i )
         pRes->pData[ ( HB_SIZE ) pArr->pData[ i ] ] += 1;
      hb_itemReturnRelease( pItem );
   }
   else
      hb_nd_errArg();
}

/* ------------------------------------------------------------------ */
/* covariance and correlation                                          */
/* ------------------------------------------------------------------ */

/* build observation matrix: rows = variables, cols = observations.
 * 1D x -> 1 variable; optional y stacked below. Caller frees. */
static double * hb_nd_varMatrix( const HB_NDARRAY * pX, const HB_NDARRAY * pY,
                                 HB_SIZE * pnVars, HB_SIZE * pnObs )
{
   HB_SIZE nVx = pX->iDim == 1 ? 1 : pX->shape[ 0 ];
   HB_SIZE nObs = pX->iDim == 1 ? pX->shape[ 0 ] : pX->shape[ 1 ];
   HB_SIZE nVy = 0;
   double * m;

   if( pY )
   {
      HB_SIZE nObsY = pY->iDim == 1 ? pY->shape[ 0 ] : pY->shape[ 1 ];

      if( nObsY != nObs )
         return NULL;
      nVy = pY->iDim == 1 ? 1 : pY->shape[ 0 ];
   }
   m = ( double * ) hb_xgrab( ( ( nVx + nVy ) && nObs ? ( nVx + nVy ) * nObs : 1 ) * sizeof( double ) );
   memcpy( m, pX->pData, nVx * nObs * sizeof( double ) );
   if( pY )
      memcpy( m + nVx * nObs, pY->pData, nVy * nObs * sizeof( double ) );
   *pnVars = nVx + nVy;
   *pnObs = nObs;
   return m;
}

/* covariance matrix (nVars x nVars) into c */
static void hb_nd_covariance( double * m, HB_SIZE nVars, HB_SIZE nObs, HB_SIZE nDDof, double * c )
{
   HB_SIZE i, j, k;
   double dDiv = ( double ) nObs - ( double ) nDDof;

   for( i = 0; i < nVars; ++i )
   {
      double dMean = 0;

      for( k = 0; k < nObs; ++k )
         dMean += m[ i * nObs + k ];
      dMean = nObs ? dMean / ( double ) nObs : 0;
      for( k = 0; k < nObs; ++k )
         m[ i * nObs + k ] -= dMean;
   }
   for( i = 0; i < nVars; ++i )
      for( j = i; j < nVars; ++j )
      {
         double s = 0;

         for( k = 0; k < nObs; ++k )
            s += m[ i * nObs + k ] * m[ j * nObs + k ];
         c[ i * nVars + j ] = c[ j * nVars + i ] = dDiv > 0 ? s / dDiv : HB_ND_NAN;
      }
}

static HB_BOOL hb_nd_validVar( const HB_NDARRAY * p )
{
   return p && ( p->iDim == 1 || p->iDim == 2 );
}

/* nd_Cov( <pX> [, <pY>] [, <nDDof>=1] ) -> <pCovMatrix> | <nVariance>
 * rows of X are variables, columns observations (NumPy convention) */
HB_FUNC( ND_COV )
{
   PHB_NDARRAY pX = hb_nd_param( 1 );
   PHB_NDARRAY pY = hb_nd_param( 2 );

   if( hb_nd_validVar( pX ) && ( HB_ISNIL( 2 ) || hb_nd_validVar( pY ) ) &&
       ( HB_ISNIL( 3 ) || ( HB_ISNUM( 3 ) && hb_parns( 3 ) >= 0 ) ) )
   {
      HB_SIZE nVars, nObs;
      HB_SIZE nDDof = HB_ISNUM( 3 ) ? ( HB_SIZE ) hb_parns( 3 ) : 1;
      double * m = hb_nd_varMatrix( pX, pY, &nVars, &nObs );

      if( m )
      {
         PHB_ITEM pItem;
         PHB_NDARRAY pRes = hb_nd_new2( nVars, nVars, HB_FALSE, &pItem );

         hb_nd_covariance( m, nVars, nObs, nDDof, pRes->pData );
         if( nVars == 1 )
         {
            hb_retnd( pRes->pData[ 0 ] );
            hb_itemRelease( pItem );
         }
         else
            hb_itemReturnRelease( pItem );
         hb_xfree( m );
      }
      else
         hb_nd_errShape();
   }
   else
      hb_nd_errArg();
}

/* nd_Corrcoef( <pX> [, <pY>] ) -> <pCorrMatrix>
 * Pearson correlation coefficients; rows of X are variables */
HB_FUNC( ND_CORRCOEF )
{
   PHB_NDARRAY pX = hb_nd_param( 1 );
   PHB_NDARRAY pY = hb_nd_param( 2 );

   if( hb_nd_validVar( pX ) && ( HB_ISNIL( 2 ) || hb_nd_validVar( pY ) ) )
   {
      HB_SIZE nVars, nObs, i, j;
      double * m = hb_nd_varMatrix( pX, pY, &nVars, &nObs );

      if( m )
      {
         PHB_ITEM pItem;
         PHB_NDARRAY pRes = hb_nd_new2( nVars, nVars, HB_FALSE, &pItem );
         double * c = pRes->pData;

         hb_nd_covariance( m, nVars, nObs, 1, c );
         for( i = 0; i < nVars; ++i )
            for( j = 0; j < nVars; ++j )
               if( i != j )
               {
                  double d = c[ i * nVars + j ] / sqrt( c[ i * nVars + i ] * c[ j * nVars + j ] );
                  /* clip rounding noise like NumPy */
                  c[ i * nVars + j ] = d > 1 ? 1 : ( d < -1 ? -1 : d );
               }
         for( i = 0; i < nVars; ++i )
            c[ i * nVars + i ] = c[ i * nVars + i ] / c[ i * nVars + i ];   /* 1, or NaN for constant */
         hb_xfree( m );
         if( nVars == 1 )
         {
            hb_retnd( c[ 0 ] );
            hb_itemRelease( pItem );
         }
         else
            hb_itemReturnRelease( pItem );
      }
      else
         hb_nd_errShape();
   }
   else
      hb_nd_errArg();
}

/* nd_Average( <pND>, [<pWeights>] [, <nAxis>] ) -> <nAvg>|<pND>
 * weighted average; without weights same as nd_Mean() */
HB_FUNC( ND_AVERAGE )
{
   PHB_NDARRAY pArr = hb_nd_param( 1 );
   PHB_NDARRAY pW = hb_nd_param( 2 );
   int iAxis = pArr ? hb_nd_parAxis( 3, pArr, 0 ) : -2;

   if( iAxis >= -1 && ( HB_ISNIL( 2 ) || pW ) )
   {
      HB_SIZE nOuter, nLen, nInner, o, in, i;

      if( iAxis == -1 )
      {
         nOuter = nInner = 1;
         nLen = pArr->nSize;
      }
      else
         hb_nd_lanes( pArr, iAxis, &nOuter, &nLen, &nInner );

      /* weights: same size as whole array (no axis) or as the axis */
      if( pW && pW->nSize != ( iAxis == -1 ? pArr->nSize : nLen ) )
      {
         hb_nd_errShape();
         return;
      }

      if( iAxis == -1 || pArr->iDim == 1 )
      {
         double s = 0, ws = 0;

         for( i = 0; i < nLen; ++i )
         {
            double w = pW ? pW->pData[ i ] : 1;
            s += w * pArr->pData[ i ];
            ws += w;
         }
         if( ws != 0 )
            hb_retnd( s / ws );
      }
      else
      {
         HB_SIZE shape[ HB_ND_MAXDIM ];
         int j = 0, d;
         PHB_ITEM pItem;
         PHB_NDARRAY pRes;

         for( d = 0; d < pArr->iDim; ++d )
            if( d != iAxis )
               shape[ j++ ] = pArr->shape[ d ];
         pRes = hb_nd_new( j, shape, HB_FALSE, &pItem );
         for( o = 0; o < nOuter; ++o )
            for( in = 0; in < nInner; ++in )
            {
               double s = 0, ws = 0;

               for( i = 0; i < nLen; ++i )
               {
                  double w = pW ? pW->pData[ i ] : 1;
                  s += w * pArr->pData[ o * nLen * nInner + in + i * nInner ];
                  ws += w;
               }
               pRes->pData[ o * nInner + in ] = ws != 0 ? s / ws : HB_ND_NAN;
            }
         hb_itemReturnRelease( pItem );
      }
   }
   else
      hb_nd_errArg();
}

/* ------------------------------------------------------------------ */
/* NaN / infinity tests                                                */
/* ------------------------------------------------------------------ */

#define HB_ND_T_ISNAN     0
#define HB_ND_T_ISINF     1
#define HB_ND_T_ISFINITE  2

static void hb_nd_test( int iTest )
{
   PHB_NDARRAY pArr = hb_nd_param( 1 );

   if( pArr || HB_ISNUM( 1 ) )
   {
      HB_SIZE n = pArr ? pArr->nSize : 1, i;
      PHB_ITEM pItem = NULL;
      PHB_NDARRAY pRes = pArr ? hb_nd_new( pArr->iDim, pArr->shape, HB_FALSE, &pItem ) : NULL;
      HB_BOOL fRes = HB_FALSE;

      for( i = 0; i < n; ++i )
      {
         double v = pArr ? pArr->pData[ i ] : hb_parnd( 1 );
         HB_BOOL fNan = v != v, fFinite = ! fNan && v - v == 0;

         fRes = iTest == HB_ND_T_ISNAN ? fNan :
                ( iTest == HB_ND_T_ISINF ? ! fNan && ! fFinite : fFinite );
         if( pRes )
            pRes->pData[ i ] = fRes ? 1 : 0;
      }
      if( pItem )
         hb_itemReturnRelease( pItem );
      else
         hb_retl( fRes );
   }
   else
      hb_nd_errArg();
}

/* ( <pND>|<nValue> ) -> <pND of 0/1> | <lResult> */
HB_FUNC( ND_ISNAN )    { hb_nd_test( HB_ND_T_ISNAN ); }
HB_FUNC( ND_ISINF )    { hb_nd_test( HB_ND_T_ISINF ); }
HB_FUNC( ND_ISFINITE ) { hb_nd_test( HB_ND_T_ISFINITE ); }

/* nd_NanToNum( <pND> [, <nNan>=0] [, <nPosInf>=largest] [, <nNegInf>=-largest] )
 *    -> <pND>  copy with NaN and infinities replaced */
HB_FUNC( ND_NANTONUM )
{
   PHB_NDARRAY pArr = hb_nd_param( 1 );

   if( pArr && ( HB_ISNIL( 2 ) || HB_ISNUM( 2 ) ) &&
       ( HB_ISNIL( 3 ) || HB_ISNUM( 3 ) ) && ( HB_ISNIL( 4 ) || HB_ISNUM( 4 ) ) )
   {
      double dNan = HB_ISNUM( 2 ) ? hb_parnd( 2 ) : 0;
      double dPos = HB_ISNUM( 3 ) ? hb_parnd( 3 ) : 1.7976931348623157e308;
      double dNeg = HB_ISNUM( 4 ) ? hb_parnd( 4 ) : -1.7976931348623157e308;
      HB_SIZE i;
      PHB_ITEM pItem;
      PHB_NDARRAY pRes = hb_nd_new( pArr->iDim, pArr->shape, HB_FALSE, &pItem );

      for( i = 0; i < pArr->nSize; ++i )
      {
         double v = pArr->pData[ i ];

         if( v != v )
            v = dNan;
         else if( v - v != 0 )
            v = v > 0 ? dPos : dNeg;
         pRes->pData[ i ] = v;
      }
      hb_itemReturnRelease( pItem );
   }
   else
      hb_nd_errArg();
}
