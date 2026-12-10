/*
 * hbnumpy - discrete Fourier transform, convolution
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
 * Complex values are passed as two real ND arrays of the same shape
 * (real part, imaginary part) and returned as { <pRe>, <pIm> }.
 * Normalization as in NumPy: forward transform not scaled, inverse
 * scaled by 1/n. Any length is supported: powers of two use iterative
 * radix-2 FFT, other lengths Bluestein's algorithm (both O(n log n)).
 */

#include <math.h>
#include <string.h>

#include "hbapi.h"
#include "hbapiitm.h"
#include "hbapierr.h"

#include "hbndarr.h"

#define HB_ND_PI  3.14159265358979323846

/* ------------------------------------------------------------------ */
/* FFT plan                                                            */
/* ------------------------------------------------------------------ */

typedef struct
{
   HB_SIZE  n;          /* transform length */
   HB_SIZE  m;          /* power of two used for computation (n or Bluestein size) */
   double * twr;        /* twiddles exp(-2 pi i k / m), k < m/2 */
   double * twi;
   HB_SIZE * rev;       /* bit reversal permutation of size m */
   /* Bluestein */
   double * cr;         /* chirp exp(-i pi k^2 / n), k < n */
   double * ci;
   double * br;         /* FFT of conj chirp sequence, size m */
   double * bi;
   double * wr;         /* work, size m */
   double * wi;
}
HB_ND_FFTPLAN;

static void hb_nd_fftPow2( const HB_ND_FFTPLAN * pl, double * re, double * im, HB_BOOL fInv )
{
   HB_SIZE m = pl->m, i, len;

   for( i = 0; i < m; ++i )
   {
      HB_SIZE j = pl->rev[ i ];
      if( j > i )
      {
         double t = re[ i ]; re[ i ] = re[ j ]; re[ j ] = t;
         t = im[ i ]; im[ i ] = im[ j ]; im[ j ] = t;
      }
   }
   for( len = 2; len <= m; len <<= 1 )
   {
      HB_SIZE half = len >> 1, step = m / len, k, j;

      for( k = 0; k < m; k += len )
         for( j = 0; j < half; ++j )
         {
            double wr = pl->twr[ j * step ];
            double wi = fInv ? -pl->twi[ j * step ] : pl->twi[ j * step ];
            HB_SIZE a = k + j, b = a + half;
            double vr = re[ b ] * wr - im[ b ] * wi;
            double vi = re[ b ] * wi + im[ b ] * wr;

            re[ b ] = re[ a ] - vr;
            im[ b ] = im[ a ] - vi;
            re[ a ] += vr;
            im[ a ] += vi;
         }
   }
}

static void hb_nd_fftPlanInit( HB_ND_FFTPLAN * pl, HB_SIZE n )
{
   HB_SIZE m = 1, i;
   int iBits = 0;

   memset( pl, 0, sizeof( *pl ) );
   pl->n = n;
   if( ( n & ( n - 1 ) ) == 0 )
      m = n;
   else
      while( m < 2 * n - 1 )
         m <<= 1;
   pl->m = m;
   while( ( ( HB_SIZE ) 1 << iBits ) < m )
      ++iBits;

   pl->twr = ( double * ) hb_xgrab( ( m / 2 + 1 ) * sizeof( double ) );
   pl->twi = ( double * ) hb_xgrab( ( m / 2 + 1 ) * sizeof( double ) );
   for( i = 0; i < m / 2; ++i )
   {
      double a = -2 * HB_ND_PI * ( double ) i / ( double ) m;
      pl->twr[ i ] = cos( a );
      pl->twi[ i ] = sin( a );
   }
   pl->rev = ( HB_SIZE * ) hb_xgrab( m * sizeof( HB_SIZE ) );
   for( i = 0; i < m; ++i )
   {
      HB_SIZE r = 0, x = i;
      int b;

      for( b = 0; b < iBits; ++b )
      {
         r = ( r << 1 ) | ( x & 1 );
         x >>= 1;
      }
      pl->rev[ i ] = r;
   }

   if( m != n )   /* Bluestein */
   {
      pl->cr = ( double * ) hb_xgrab( n * sizeof( double ) );
      pl->ci = ( double * ) hb_xgrab( n * sizeof( double ) );
      pl->br = ( double * ) hb_xgrabz( m * sizeof( double ) );
      pl->bi = ( double * ) hb_xgrabz( m * sizeof( double ) );
      pl->wr = ( double * ) hb_xgrab( m * sizeof( double ) );
      pl->wi = ( double * ) hb_xgrab( m * sizeof( double ) );
      for( i = 0; i < n; ++i )
      {
         /* k^2 mod 2n keeps the angle small and accurate */
         HB_U64 k2 = ( ( HB_U64 ) i * ( HB_U64 ) i ) % ( 2 * ( HB_U64 ) n );
         double a = -HB_ND_PI * ( double ) k2 / ( double ) n;

         pl->cr[ i ] = cos( a );
         pl->ci[ i ] = sin( a );
      }
      pl->br[ 0 ] = pl->cr[ 0 ];
      pl->bi[ 0 ] = -pl->ci[ 0 ];
      for( i = 1; i < n; ++i )
      {
         pl->br[ i ] = pl->br[ m - i ] = pl->cr[ i ];
         pl->bi[ i ] = pl->bi[ m - i ] = -pl->ci[ i ];
      }
      hb_nd_fftPow2( pl, pl->br, pl->bi, HB_FALSE );
   }
}

static void hb_nd_fftPlanFree( HB_ND_FFTPLAN * pl )
{
   hb_xfree( pl->twr );
   hb_xfree( pl->twi );
   hb_xfree( pl->rev );
   if( pl->cr )
   {
      hb_xfree( pl->cr );
      hb_xfree( pl->ci );
      hb_xfree( pl->br );
      hb_xfree( pl->bi );
      hb_xfree( pl->wr );
      hb_xfree( pl->wi );
   }
}

/* unscaled DFT of length pl->n in place (fInv: exp(+i...)) */
static void hb_nd_fftExec( HB_ND_FFTPLAN * pl, double * re, double * im, HB_BOOL fInv )
{
   HB_SIZE n = pl->n, m = pl->m, i;

   if( n <= 1 )
      return;
   if( m == n )
   {
      hb_nd_fftPow2( pl, re, im, fInv );
      return;
   }
   /* inverse via conjugation: IDFT(x) = conj( DFT( conj(x) ) ) */
   for( i = 0; i < n; ++i )
   {
      double xi = fInv ? -im[ i ] : im[ i ];
      pl->wr[ i ] = re[ i ] * pl->cr[ i ] - xi * pl->ci[ i ];
      pl->wi[ i ] = re[ i ] * pl->ci[ i ] + xi * pl->cr[ i ];
   }
   for( ; i < m; ++i )
      pl->wr[ i ] = pl->wi[ i ] = 0;
   hb_nd_fftPow2( pl, pl->wr, pl->wi, HB_FALSE );
   for( i = 0; i < m; ++i )
   {
      double r = pl->wr[ i ] * pl->br[ i ] - pl->wi[ i ] * pl->bi[ i ];
      pl->wi[ i ] = pl->wr[ i ] * pl->bi[ i ] + pl->wi[ i ] * pl->br[ i ];
      pl->wr[ i ] = r;
   }
   hb_nd_fftPow2( pl, pl->wr, pl->wi, HB_TRUE );
   for( i = 0; i < n; ++i )
   {
      double ar = pl->wr[ i ] / ( double ) m, ai = pl->wi[ i ] / ( double ) m;
      double yr = ar * pl->cr[ i ] - ai * pl->ci[ i ];
      double yi = ar * pl->ci[ i ] + ai * pl->cr[ i ];

      re[ i ] = yr;
      im[ i ] = fInv ? -yi : yi;
   }
}

/* ------------------------------------------------------------------ */
/* helpers                                                             */
/* ------------------------------------------------------------------ */

static PHB_ITEM hb_nd_pairItem( PHB_ITEM p1, PHB_ITEM p2 )
{
   PHB_ITEM pRet = hb_itemArrayNew( 2 );

   hb_arraySetForward( pRet, 1, p1 );
   hb_arraySetForward( pRet, 2, p2 );
   hb_itemRelease( p1 );
   hb_itemRelease( p2 );
   return pRet;
}

/* axis param: NIL -> last; 1-based, negative from end; -1 on error */
static int hb_nd_fftAxis( int iParam, const HB_NDARRAY * pArr )
{
   int iAxis;

   if( HB_ISNIL( iParam ) )
      return pArr->iDim - 1;
   if( ! HB_ISNUM( iParam ) )
      return -1;
   iAxis = hb_parni( iParam );
   if( iAxis < 0 )
      iAxis += pArr->iDim + 1;
   if( iAxis < 1 || iAxis > pArr->iDim )
      return -1;
   return iAxis - 1;
}

/* transform along axis: input (pRe, pIm may be NULL), output length nOut
 * (input truncated or zero padded); fInv scales by 1/nOut.
 * fRealOut: only real result (for irfft), fHalf: keep only nOut/2+1 bins
 * (rfft, computed with full length nOut) */
static void hb_nd_fftAlong( const HB_NDARRAY * pRe, const HB_NDARRAY * pIm, int iAxis,
                            HB_SIZE nOut, HB_BOOL fInv, HB_BOOL fHalf,
                            PHB_ITEM * ppRe, PHB_ITEM * ppIm )
{
   HB_SIZE shape[ HB_ND_MAXDIM ], nOuter = 1, nInner = 1, nLen, nKeep, o, in, i;
   PHB_NDARRAY aRe, aIm;
   HB_ND_FFTPLAN plan;
   double * re, * im;
   int d;

   for( d = 0; d < pRe->iDim; ++d )
   {
      if( d < iAxis )
         nOuter *= pRe->shape[ d ];
      else if( d > iAxis )
         nInner *= pRe->shape[ d ];
   }
   nLen = pRe->shape[ iAxis ];
   nKeep = fHalf ? nOut / 2 + 1 : nOut;
   memcpy( shape, pRe->shape, sizeof( shape ) );
   shape[ iAxis ] = nKeep;
   aRe = hb_nd_new( pRe->iDim, shape, HB_FALSE, ppRe );
   aIm = hb_nd_new( pRe->iDim, shape, HB_FALSE, ppIm );

   hb_nd_fftPlanInit( &plan, nOut );
   re = ( double * ) hb_xgrab( nOut * sizeof( double ) );
   im = ( double * ) hb_xgrab( nOut * sizeof( double ) );

   for( o = 0; o < nOuter; ++o )
      for( in = 0; in < nInner; ++in )
      {
         HB_SIZE nSrc = o * nLen * nInner + in, nDst = o * nKeep * nInner + in;

         for( i = 0; i < nOut; ++i )
         {
            if( i < nLen )
            {
               re[ i ] = pRe->pData[ nSrc + i * nInner ];
               im[ i ] = pIm ? pIm->pData[ nSrc + i * nInner ] : 0;
            }
            else
               re[ i ] = im[ i ] = 0;
         }
         hb_nd_fftExec( &plan, re, im, fInv );
         for( i = 0; i < nKeep; ++i )
         {
            double s = fInv ? 1 / ( double ) nOut : 1;
            aRe->pData[ nDst + i * nInner ] = re[ i ] * s;
            aIm->pData[ nDst + i * nInner ] = im[ i ] * s;
         }
      }
   hb_xfree( im );
   hb_xfree( re );
   hb_nd_fftPlanFree( &plan );
}

/* common parameter check for ( <pRe> [, <pIm>] [, <nN>] [, <nAxis>] ) */
static HB_BOOL hb_nd_fftParams( PHB_NDARRAY * ppRe, PHB_NDARRAY * ppIm, int * piAxis, HB_SIZE * pnOut )
{
   PHB_NDARRAY pRe = hb_nd_param( 1 );
   PHB_NDARRAY pIm = hb_nd_param( 2 );
   int iAxis;

   if( ! pRe || ( ! HB_ISNIL( 2 ) && ! pIm ) ||
       ( pIm && ( pIm->iDim != pRe->iDim ||
                  memcmp( pIm->shape, pRe->shape, pRe->iDim * sizeof( HB_SIZE ) ) != 0 ) ) )
      return HB_FALSE;
   iAxis = hb_nd_fftAxis( 4, pRe );
   if( iAxis < 0 )
      return HB_FALSE;
   if( HB_ISNUM( 3 ) )
   {
      if( hb_parns( 3 ) < 1 )
         return HB_FALSE;
      *pnOut = ( HB_SIZE ) hb_parns( 3 );
   }
   else if( HB_ISNIL( 3 ) )
      *pnOut = pRe->shape[ iAxis ];
   else
      return HB_FALSE;
   if( *pnOut == 0 )
      return HB_FALSE;
   *ppRe = pRe;
   *ppIm = pIm;
   *piAxis = iAxis;
   return HB_TRUE;
}

static void hb_nd_fftFunc( HB_BOOL fInv )
{
   PHB_NDARRAY pRe, pIm;
   int iAxis;
   HB_SIZE nOut;

   if( hb_nd_fftParams( &pRe, &pIm, &iAxis, &nOut ) )
   {
      PHB_ITEM pR, pI;

      hb_nd_fftAlong( pRe, pIm, iAxis, nOut, fInv, HB_FALSE, &pR, &pI );
      hb_itemReturnRelease( hb_nd_pairItem( pR, pI ) );
   }
   else
      hb_nd_errArg();
}

/* nd_FFT( <pRe> [, <pIm>] [, <nN>] [, <nAxis>=-1] ) -> { <pRe>, <pIm> } */
HB_FUNC( ND_FFT )  { hb_nd_fftFunc( HB_FALSE ); }
/* nd_IFFT( <pRe> [, <pIm>] [, <nN>] [, <nAxis>=-1] ) -> { <pRe>, <pIm> } */
HB_FUNC( ND_IFFT ) { hb_nd_fftFunc( HB_TRUE ); }

/* nd_RFFT( <pReal> [, <nN>] [, <nAxis>=-1] ) -> { <pRe>, <pIm> }
 * spectrum of real signal, only non-negative frequencies (n/2+1 values) */
HB_FUNC( ND_RFFT )
{
   PHB_NDARRAY pArr = hb_nd_param( 1 );
   int iAxis = pArr ? hb_nd_fftAxis( 3, pArr ) : -1;

   if( iAxis >= 0 && ( HB_ISNIL( 2 ) || ( HB_ISNUM( 2 ) && hb_parns( 2 ) >= 1 ) ) &&
       ( HB_ISNUM( 2 ) || pArr->shape[ iAxis ] > 0 ) )
   {
      HB_SIZE nOut = HB_ISNUM( 2 ) ? ( HB_SIZE ) hb_parns( 2 ) : pArr->shape[ iAxis ];
      PHB_ITEM pR, pI;

      hb_nd_fftAlong( pArr, NULL, iAxis, nOut, HB_FALSE, HB_TRUE, &pR, &pI );
      hb_itemReturnRelease( hb_nd_pairItem( pR, pI ) );
   }
   else
      hb_nd_errArg();
}

/* nd_IRFFT( <pRe>, <pIm> [, <nN>=2*(m-1)] [, <nAxis>=-1] ) -> <pReal>
 * inverse of nd_RFFT() */
HB_FUNC( ND_IRFFT )
{
   PHB_NDARRAY pRe, pIm;
   int iAxis;
   HB_SIZE nIn;

   if( hb_nd_fftParams( &pRe, &pIm, &iAxis, &nIn ) )
   {
      HB_SIZE m = pRe->shape[ iAxis ];
      HB_SIZE nOut = HB_ISNUM( 3 ) ? nIn : ( m > 1 ? 2 * ( m - 1 ) : 1 );
      HB_SIZE shape[ HB_ND_MAXDIM ], nOuter = 1, nInner = 1, o, in, k;
      HB_SIZE nHalf = nOut / 2 + 1;
      PHB_ITEM pItem;
      PHB_NDARRAY pRes;
      HB_ND_FFTPLAN plan;
      double * re, * im;
      int d;

      for( d = 0; d < pRe->iDim; ++d )
      {
         if( d < iAxis )
            nOuter *= pRe->shape[ d ];
         else if( d > iAxis )
            nInner *= pRe->shape[ d ];
      }
      memcpy( shape, pRe->shape, sizeof( shape ) );
      shape[ iAxis ] = nOut;
      pRes = hb_nd_new( pRe->iDim, shape, HB_FALSE, &pItem );
      hb_nd_fftPlanInit( &plan, nOut );
      re = ( double * ) hb_xgrab( nOut * sizeof( double ) );
      im = ( double * ) hb_xgrab( nOut * sizeof( double ) );

      for( o = 0; o < nOuter; ++o )
         for( in = 0; in < nInner; ++in )
         {
            HB_SIZE nSrc = o * m * nInner + in;

            /* rebuild Hermitian symmetric spectrum */
            for( k = 0; k < nHalf; ++k )
            {
               if( k < m )
               {
                  re[ k ] = pRe->pData[ nSrc + k * nInner ];
                  im[ k ] = pIm ? pIm->pData[ nSrc + k * nInner ] : 0;
               }
               else
                  re[ k ] = im[ k ] = 0;
            }
            im[ 0 ] = 0;
            if( nOut % 2 == 0 )
               im[ nOut / 2 ] = 0;
            for( k = nHalf; k < nOut; ++k )
            {
               re[ k ] = re[ nOut - k ];
               im[ k ] = -im[ nOut - k ];
            }
            hb_nd_fftExec( &plan, re, im, HB_TRUE );
            for( k = 0; k < nOut; ++k )
               pRes->pData[ o * nOut * nInner + in + k * nInner ] = re[ k ] / ( double ) nOut;
         }
      hb_xfree( im );
      hb_xfree( re );
      hb_nd_fftPlanFree( &plan );
      hb_itemReturnRelease( pItem );
   }
   else
      hb_nd_errArg();
}

static void hb_nd_fft2( HB_BOOL fInv )
{
   PHB_NDARRAY pRe = hb_nd_param( 1 );
   PHB_NDARRAY pIm = hb_nd_param( 2 );

   if( pRe && pRe->iDim >= 2 && pRe->nSize > 0 && ( HB_ISNIL( 2 ) ||
       ( pIm && pIm->iDim == pRe->iDim &&
         memcmp( pIm->shape, pRe->shape, pRe->iDim * sizeof( HB_SIZE ) ) == 0 ) ) )
   {
      PHB_ITEM pR1, pI1, pR2, pI2;
      int iLast = pRe->iDim - 1;

      hb_nd_fftAlong( pRe, pIm, iLast, pRe->shape[ iLast ], fInv, HB_FALSE, &pR1, &pI1 );
      hb_nd_fftAlong( hb_nd_itemArr( pR1 ), hb_nd_itemArr( pI1 ), iLast - 1,
                      pRe->shape[ iLast - 1 ], fInv, HB_FALSE, &pR2, &pI2 );
      hb_itemRelease( pR1 );
      hb_itemRelease( pI1 );
      hb_itemReturnRelease( hb_nd_pairItem( pR2, pI2 ) );
   }
   else
      hb_nd_errArg();
}

/* nd_FFT2( <pRe> [, <pIm>] ) -> { <pRe>, <pIm> }  2D transform over last two axes */
HB_FUNC( ND_FFT2 )  { hb_nd_fft2( HB_FALSE ); }
HB_FUNC( ND_IFFT2 ) { hb_nd_fft2( HB_TRUE ); }

/* nd_FFTFreq( <nN> [, <nD>=1] ) -> <pND>  sample frequencies for nd_FFT() */
HB_FUNC( ND_FFTFREQ )
{
   if( HB_ISNUM( 1 ) && hb_parns( 1 ) >= 1 && ( HB_ISNIL( 2 ) || ( HB_ISNUM( 2 ) && hb_parnd( 2 ) != 0 ) ) )
   {
      HB_SIZE n = ( HB_SIZE ) hb_parns( 1 ), i;
      double d = HB_ISNUM( 2 ) ? hb_parnd( 2 ) : 1;
      PHB_ITEM pItem;
      PHB_NDARRAY pRes = hb_nd_new1( n, HB_FALSE, &pItem );

      for( i = 0; i < n; ++i )
      {
         double k = i < ( n + 1 ) / 2 ? ( double ) i : ( double ) i - ( double ) n;
         pRes->pData[ i ] = k / ( ( double ) n * d );
      }
      hb_itemReturnRelease( pItem );
   }
   else
      hb_nd_errArg();
}

/* nd_RFFTFreq( <nN> [, <nD>=1] ) -> <pND>  frequencies for nd_RFFT() */
HB_FUNC( ND_RFFTFREQ )
{
   if( HB_ISNUM( 1 ) && hb_parns( 1 ) >= 1 && ( HB_ISNIL( 2 ) || ( HB_ISNUM( 2 ) && hb_parnd( 2 ) != 0 ) ) )
   {
      HB_SIZE n = ( HB_SIZE ) hb_parns( 1 ), i;
      double d = HB_ISNUM( 2 ) ? hb_parnd( 2 ) : 1;
      PHB_ITEM pItem;
      PHB_NDARRAY pRes = hb_nd_new1( n / 2 + 1, HB_FALSE, &pItem );

      for( i = 0; i <= n / 2; ++i )
         pRes->pData[ i ] = ( double ) i / ( ( double ) n * d );
      hb_itemReturnRelease( pItem );
   }
   else
      hb_nd_errArg();
}

/* roll along every axis (or one axis) by +/- len/2 */
static void hb_nd_shift( HB_BOOL fInv )
{
   PHB_NDARRAY pArr = hb_nd_param( 1 );
   int iOnly = -2;

   if( pArr && ! HB_ISNIL( 2 ) )
      iOnly = hb_nd_fftAxis( 2, pArr );

   if( pArr && iOnly != -1 )
   {
      PHB_ITEM pItem;
      PHB_NDARRAY pRes = hb_nd_new( pArr->iDim, pArr->shape, HB_FALSE, &pItem );
      HB_SIZE nShift[ HB_ND_MAXDIM ], idx[ HB_ND_MAXDIM ], i;
      int d;

      for( d = 0; d < pArr->iDim; ++d )
      {
         HB_SIZE n = pArr->shape[ d ];

         if( iOnly >= 0 && d != iOnly )
            nShift[ d ] = 0;
         else
            nShift[ d ] = fInv ? n - n / 2 : n / 2;   /* destination offset */
         idx[ d ] = 0;
      }
      for( i = 0; i < pArr->nSize; ++i )
      {
         HB_SIZE nDst = 0;

         for( d = 0; d < pArr->iDim; ++d )
         {
            HB_SIZE n = pArr->shape[ d ];
            nDst = nDst * n + ( n ? ( idx[ d ] + nShift[ d ] ) % n : 0 );
         }
         pRes->pData[ nDst ] = pArr->pData[ i ];
         for( d = pArr->iDim - 1; d >= 0; --d )   /* next index (row-major) */
         {
            if( ++idx[ d ] < pArr->shape[ d ] )
               break;
            idx[ d ] = 0;
         }
      }
      hb_itemReturnRelease( pItem );
   }
   else
      hb_nd_errArg();
}

/* nd_FFTShift( <pND> [, <nAxis>] ) -> <pND>  zero frequency to the center */
HB_FUNC( ND_FFTSHIFT )  { hb_nd_shift( HB_FALSE ); }
/* nd_IFFTShift( <pND> [, <nAxis>] ) -> <pND>  inverse of nd_FFTShift() */
HB_FUNC( ND_IFFTSHIFT ) { hb_nd_shift( HB_TRUE ); }

/* ------------------------------------------------------------------ */
/* complex helpers                                                     */
/* ------------------------------------------------------------------ */

static void hb_nd_complexUnary( HB_BOOL fAngle )
{
   PHB_NDARRAY pRe = hb_nd_param( 1 );
   PHB_NDARRAY pIm = hb_nd_param( 2 );

   if( pRe && pIm && pRe->iDim == pIm->iDim &&
       memcmp( pIm->shape, pRe->shape, pRe->iDim * sizeof( HB_SIZE ) ) == 0 )
   {
      PHB_ITEM pItem;
      PHB_NDARRAY pRes = hb_nd_new( pRe->iDim, pRe->shape, HB_FALSE, &pItem );
      HB_SIZE i;

      for( i = 0; i < pRe->nSize; ++i )
      {
         double x = pRe->pData[ i ], y = pIm->pData[ i ];
         pRes->pData[ i ] = fAngle ? atan2( y, x ) : hypot( x, y );
      }
      hb_itemReturnRelease( pItem );
   }
   else
      hb_nd_errArg();
}

/* nd_CAbs( <pRe>, <pIm> ) -> <pND>  magnitude |z| (amplitude spectrum) */
HB_FUNC( ND_CABS )  { hb_nd_complexUnary( HB_FALSE ); }
/* nd_Angle( <pRe>, <pIm> ) -> <pND>  phase in radians, -pi..pi */
HB_FUNC( ND_ANGLE ) { hb_nd_complexUnary( HB_TRUE ); }

/* ------------------------------------------------------------------ */
/* convolution / correlation (1D)                                      */
/* ------------------------------------------------------------------ */

#define HB_ND_CONV_FULL   0
#define HB_ND_CONV_SAME   1
#define HB_ND_CONV_VALID  2

/* full convolution of a (n) and v (m) into r (n+m-1) */
static void hb_nd_convFull( const double * a, HB_SIZE n, const double * v, HB_SIZE m, double * r )
{
   HB_SIZE nR = n + m - 1, i, j;

   if( n < 64 || m < 64 )   /* direct is faster and exact for short kernels */
   {
      memset( r, 0, nR * sizeof( double ) );
      for( i = 0; i < n; ++i )
         if( a[ i ] != 0 )
            for( j = 0; j < m; ++j )
               r[ i + j ] += a[ i ] * v[ j ];
   }
   else
   {
      HB_SIZE nF = 1;
      HB_ND_FFTPLAN plan;
      double * ar, * ai, * vr, * vi;

      while( nF < nR )
         nF <<= 1;
      hb_nd_fftPlanInit( &plan, nF );
      ar = ( double * ) hb_xgrabz( nF * sizeof( double ) );
      ai = ( double * ) hb_xgrabz( nF * sizeof( double ) );
      vr = ( double * ) hb_xgrabz( nF * sizeof( double ) );
      vi = ( double * ) hb_xgrabz( nF * sizeof( double ) );
      memcpy( ar, a, n * sizeof( double ) );
      memcpy( vr, v, m * sizeof( double ) );
      hb_nd_fftExec( &plan, ar, ai, HB_FALSE );
      hb_nd_fftExec( &plan, vr, vi, HB_FALSE );
      for( i = 0; i < nF; ++i )
      {
         double t = ar[ i ] * vr[ i ] - ai[ i ] * vi[ i ];
         ai[ i ] = ar[ i ] * vi[ i ] + ai[ i ] * vr[ i ];
         ar[ i ] = t;
      }
      hb_nd_fftExec( &plan, ar, ai, HB_TRUE );
      for( i = 0; i < nR; ++i )
         r[ i ] = ar[ i ] / ( double ) nF;
      hb_xfree( vi );
      hb_xfree( vr );
      hb_xfree( ai );
      hb_xfree( ar );
      hb_nd_fftPlanFree( &plan );
   }
}

static void hb_nd_convolve( HB_BOOL fCorrelate )
{
   PHB_NDARRAY pA = hb_nd_param( 1 );
   PHB_NDARRAY pV = hb_nd_param( 2 );
   const char * szMode = hb_parc( 3 );
   int iMode = fCorrelate ? HB_ND_CONV_VALID : HB_ND_CONV_FULL;

   if( szMode )
   {
      if( hb_stricmp( szMode, "full" ) == 0 )
         iMode = HB_ND_CONV_FULL;
      else if( hb_stricmp( szMode, "same" ) == 0 )
         iMode = HB_ND_CONV_SAME;
      else if( hb_stricmp( szMode, "valid" ) == 0 )
         iMode = HB_ND_CONV_VALID;
      else
         iMode = -1;
   }

   if( pA && pV && pA->iDim == 1 && pV->iDim == 1 && pA->nSize && pV->nSize &&
       iMode >= 0 && ( HB_ISNIL( 3 ) || szMode ) )
   {
      HB_SIZE n = pA->nSize, m = pV->nSize, nFull = n + m - 1, nLen, nOff, i;
      double * r = ( double * ) hb_xgrab( nFull * sizeof( double ) );
      double * v = ( double * ) hb_xgrab( m * sizeof( double ) );
      PHB_ITEM pItem;
      PHB_NDARRAY pRes;

      /* correlate(a, v) = convolve(a, reversed v) */
      for( i = 0; i < m; ++i )
         v[ i ] = fCorrelate ? pV->pData[ m - 1 - i ] : pV->pData[ i ];
      hb_nd_convFull( pA->pData, n, v, m, r );

      switch( iMode )
      {
         case HB_ND_CONV_SAME:
            nLen = HB_MAX( n, m );
            nOff = ( nFull - nLen ) / 2;
            break;
         case HB_ND_CONV_VALID:
            nLen = HB_MAX( n, m ) - HB_MIN( n, m ) + 1;
            nOff = HB_MIN( n, m ) - 1;
            break;
         default:
            nLen = nFull;
            nOff = 0;
      }
      pRes = hb_nd_new1( nLen, HB_FALSE, &pItem );
      memcpy( pRes->pData, r + nOff, nLen * sizeof( double ) );
      hb_xfree( v );
      hb_xfree( r );
      hb_itemReturnRelease( pItem );
   }
   else
      hb_nd_errArg();
}

/* nd_Convolve( <pA>, <pV> [, <cMode>="full"|"same"|"valid"] ) -> <pND> */
HB_FUNC( ND_CONVOLVE ) { hb_nd_convolve( HB_FALSE ); }
/* nd_Correlate( <pA>, <pV> [, <cMode>="valid"] ) -> <pND> */
HB_FUNC( ND_CORRELATE ) { hb_nd_convolve( HB_TRUE ); }
