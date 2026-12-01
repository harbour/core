/*
 * hbnumpy - random numbers (numpy.random like functions)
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
 * Generator: xoshiro256** (Blackman & Vigna, public domain algorithm),
 * seeded through SplitMix64. Each thread has its own generator state;
 * without nd_Seed() it is seeded from time and thread specific address.
 * NOT suitable for cryptography.
 *
 * <xShape> parameter: NIL -> single number is returned,
 *                     <nLen> or <aShape> -> ND array of that shape
 * Integers are inclusive on both ends (like hb_RandomInt(), FOR..NEXT),
 * positions returned by nd_Choice()/nd_Permutation( n ) are 1-based.
 */

#include <math.h>
#include <string.h>

#include "hbapi.h"
#include "hbapiitm.h"
#include "hbapierr.h"
#include "hbstack.h"
#include "hbdate.h"

#include "hbndarr.h"

typedef struct
{
   HB_BOOL fSeeded;
   HB_U64  s[ 4 ];
   HB_BOOL fSpare;      /* cached second normal deviate */
   double  dSpare;
}
HB_ND_RNG, * PHB_ND_RNG;

static HB_TSD_NEW( s_rng, sizeof( HB_ND_RNG ), NULL, NULL );

static HB_U64 hb_nd_splitmix( HB_U64 * px )
{
   HB_U64 z = ( *px += HB_ULL( 0x9E3779B97F4A7C15 ) );

   z = ( z ^ ( z >> 30 ) ) * HB_ULL( 0xBF58476D1CE4E5B9 );
   z = ( z ^ ( z >> 27 ) ) * HB_ULL( 0x94D049BB133111EB );
   return z ^ ( z >> 31 );
}

static void hb_nd_rngSeed( PHB_ND_RNG pRng, HB_U64 nSeed )
{
   int i;

   for( i = 0; i < 4; ++i )
      pRng->s[ i ] = hb_nd_splitmix( &nSeed );
   pRng->fSeeded = HB_TRUE;
   pRng->fSpare = HB_FALSE;
}

static PHB_ND_RNG hb_nd_rng( void )
{
   PHB_ND_RNG pRng = ( PHB_ND_RNG ) hb_stackGetTSD( &s_rng );

   if( ! pRng->fSeeded )
      hb_nd_rngSeed( pRng, ( HB_U64 ) hb_dateMilliSeconds() ^
                           ( ( HB_U64 ) ( HB_PTRUINT ) pRng << 16 ) ^
                           ( HB_U64 ) hb_timerGet() );
   return pRng;
}

#define HB_ND_ROTL( x, k )  ( ( ( x ) << ( k ) ) | ( ( x ) >> ( 64 - ( k ) ) ) )

static HB_U64 hb_nd_next( PHB_ND_RNG r )
{
   HB_U64 result = HB_ND_ROTL( r->s[ 1 ] * 5, 7 ) * 9;
   HB_U64 t = r->s[ 1 ] << 17;

   r->s[ 2 ] ^= r->s[ 0 ];
   r->s[ 3 ] ^= r->s[ 1 ];
   r->s[ 1 ] ^= r->s[ 2 ];
   r->s[ 0 ] ^= r->s[ 3 ];
   r->s[ 2 ] ^= t;
   r->s[ 3 ] = HB_ND_ROTL( r->s[ 3 ], 45 );
   return result;
}

/* uniform double in [0, 1) with 53 random bits */
static double hb_nd_unif( PHB_ND_RNG r )
{
   return ( double ) ( hb_nd_next( r ) >> 11 ) * ( 1.0 / 9007199254740992.0 );
}

/* uniform double in (0, 1) - safe for log() */
static double hb_nd_unifPos( PHB_ND_RNG r )
{
   double d;

   do
      d = hb_nd_unif( r );
   while( d == 0 );
   return d;
}

/* unbiased integer in [0, nRange) - nRange > 0 (rejection sampling) */
static HB_U64 hb_nd_below( PHB_ND_RNG r, HB_U64 nRange )
{
   HB_U64 nLimit = ( ( HB_U64 ) 0 - nRange ) % nRange;   /* 2^64 mod nRange */
   HB_U64 x;

   do
      x = hb_nd_next( r );
   while( x < nLimit );
   return x % nRange;
}

/* standard normal - Marsaglia polar method */
static double hb_nd_normal( PHB_ND_RNG r )
{
   double u, v, s;

   if( r->fSpare )
   {
      r->fSpare = HB_FALSE;
      return r->dSpare;
   }
   do
   {
      u = 2 * hb_nd_unif( r ) - 1;
      v = 2 * hb_nd_unif( r ) - 1;
      s = u * u + v * v;
   }
   while( s >= 1 || s == 0 );
   s = sqrt( -2 * log( s ) / s );
   r->dSpare = v * s;
   r->fSpare = HB_TRUE;
   return u * s;
}

/* gamma(shape k, scale 1) - Marsaglia & Tsang */
static double hb_nd_gamma( PHB_ND_RNG r, double k )
{
   double d, c, x, v, u;

   if( k < 1 )
      return hb_nd_gamma( r, k + 1 ) * pow( hb_nd_unifPos( r ), 1 / k );

   d = k - 1.0 / 3;
   c = 1 / sqrt( 9 * d );
   for( ;; )
   {
      do
      {
         x = hb_nd_normal( r );
         v = 1 + c * x;
      }
      while( v <= 0 );
      v = v * v * v;
      u = hb_nd_unifPos( r );
      if( u < 1 - 0.0331 * x * x * x * x )
         return d * v;
      if( log( u ) < 0.5 * x * x + d * ( 1 - v + log( v ) ) )
         return d * v;
   }
}

static double hb_nd_beta( PHB_ND_RNG r, double a, double b )
{
   double x = hb_nd_gamma( r, a );
   double y = hb_nd_gamma( r, b );

   return x / ( x + y );
}

/* Poisson: Knuth for small lambda, PTRS (Hormann 1993) for lambda >= 10 */
static double hb_nd_poisson( PHB_ND_RNG r, double lam )
{
   if( lam <= 0 )
      return 0;
   if( lam < 10 )
   {
      double L = exp( -lam ), p = 1;
      double k = -1;

      do
      {
         k += 1;
         p *= hb_nd_unif( r );
      }
      while( p > L );
      return k;
   }
   else
   {
      double slam = sqrt( lam ), loglam = log( lam );
      double b = 0.931 + 2.53 * slam;
      double a = -0.059 + 0.02483 * b;
      double invalpha = 1.1239 + 1.1328 / ( b - 3.4 );
      double vr = 0.9277 - 3.6224 / ( b - 2 );

      for( ;; )
      {
         double U = hb_nd_unif( r ) - 0.5;
         double V = hb_nd_unifPos( r );
         double us = 0.5 - fabs( U );
         double k = floor( ( 2 * a / us + b ) * U + lam + 0.43 );

         if( us >= 0.07 && V <= vr )
            return k;
         if( k < 0 || ( us < 0.013 && V > us ) )
            continue;
         if( log( V ) + log( invalpha ) - log( a / ( us * us ) + b ) <=
             -lam + k * loglam - lgamma( k + 1 ) )
            return k;
      }
   }
}

/* binomial: exact, Knuth TAOCP 3.4.1 (beta splitting) + inversion */
static double hb_nd_binomial( PHB_ND_RNG r, double n, double p )
{
   double k = 0;

   if( n <= 0 || p <= 0 )
      return 0;
   if( p >= 1 )
      return n;

   while( n > 40 )
   {
      double a = floor( 1 + n / 2 ), b = n + 1 - a;
      double x = hb_nd_beta( r, a, b );

      if( x >= p )
      {
         n = a - 1;
         p = p / x;
      }
      else
      {
         k += a;
         n = b - 1;
         p = ( p - x ) / ( 1 - x );
      }
   }
   while( n-- > 0 )      /* n <= 40: Bernoulli trials */
      if( hb_nd_unif( r ) < p )
         k += 1;
   return k;
}

/* ------------------------------------------------------------------ */
/* result helpers                                                      */
/* ------------------------------------------------------------------ */

typedef double ( * HB_ND_SAMPLER )( PHB_ND_RNG r, const double * args );

/* shape at iParam (NIL = scalar); fills with sampler */
static void hb_nd_sample( int iParam, HB_ND_SAMPLER sampler, const double * args )
{
   PHB_ND_RNG r = hb_nd_rng();

   if( HB_ISNIL( iParam ) )
      hb_retnd( sampler( r, args ) );
   else
   {
      HB_SIZE shape[ HB_ND_MAXDIM ];
      PHB_ITEM pShape = hb_param( iParam, HB_IT_ANY );
      int iDim = 0;

      if( HB_IS_NUMERIC( pShape ) && hb_itemGetNS( pShape ) >= 0 )
      {
         shape[ 0 ] = ( HB_SIZE ) hb_itemGetNS( pShape );
         iDim = 1;
      }
      else if( HB_IS_ARRAY( pShape ) && hb_arrayLen( pShape ) >= 1 &&
               hb_arrayLen( pShape ) <= HB_ND_MAXDIM )
      {
         HB_SIZE i;

         for( i = 0; i < hb_arrayLen( pShape ); ++i )
         {
            if( ! ( hb_arrayGetType( pShape, i + 1 ) & HB_IT_NUMERIC ) ||
                hb_arrayGetNS( pShape, i + 1 ) < 0 )
               break;
            shape[ i ] = ( HB_SIZE ) hb_arrayGetNS( pShape, i + 1 );
         }
         if( i == hb_arrayLen( pShape ) )
            iDim = ( int ) i;
      }

      if( iDim )
      {
         PHB_ITEM pItem;
         PHB_NDARRAY pRes = hb_nd_new( iDim, shape, HB_FALSE, &pItem );
         HB_SIZE n;

         for( n = 0; n < pRes->nSize; ++n )
            pRes->pData[ n ] = sampler( r, args );
         hb_itemReturnRelease( pItem );
      }
      else
         hb_nd_errArg();
   }
}

static double s_uniform( PHB_ND_RNG r, const double * a )     { return a[ 0 ] + ( a[ 1 ] - a[ 0 ] ) * hb_nd_unif( r ); }
static double s_normal( PHB_ND_RNG r, const double * a )      { return a[ 0 ] + a[ 1 ] * hb_nd_normal( r ); }
static double s_lognormal( PHB_ND_RNG r, const double * a )   { return exp( a[ 0 ] + a[ 1 ] * hb_nd_normal( r ) ); }
static double s_exponential( PHB_ND_RNG r, const double * a ) { return -a[ 0 ] * log( hb_nd_unifPos( r ) ); }
static double s_gamma( PHB_ND_RNG r, const double * a )       { return a[ 1 ] * hb_nd_gamma( r, a[ 0 ] ); }
static double s_beta( PHB_ND_RNG r, const double * a )        { return hb_nd_beta( r, a[ 0 ], a[ 1 ] ); }
static double s_chisq( PHB_ND_RNG r, const double * a )       { return 2 * hb_nd_gamma( r, a[ 0 ] / 2 ); }
static double s_poisson( PHB_ND_RNG r, const double * a )     { return hb_nd_poisson( r, a[ 0 ] ); }
static double s_binomial( PHB_ND_RNG r, const double * a )    { return hb_nd_binomial( r, a[ 0 ], a[ 1 ] ); }

static double s_randint( PHB_ND_RNG r, const double * a )
{
   /* a[0] = low, a[1] = range size (high - low + 1) */
   return a[ 0 ] + ( double ) hb_nd_below( r, ( HB_U64 ) a[ 1 ] );
}

/* ------------------------------------------------------------------ */
/* public functions                                                    */
/* ------------------------------------------------------------------ */

/* nd_Seed( [<nSeed>] ) -> NIL
 * fixed seed gives repeatable sequence in current thread;
 * without parameter reseeds from time */
HB_FUNC( ND_SEED )
{
   PHB_ND_RNG pRng = ( PHB_ND_RNG ) hb_stackGetTSD( &s_rng );

   if( HB_ISNUM( 1 ) )
      hb_nd_rngSeed( pRng, ( HB_U64 ) hb_parnint( 1 ) );
   else if( HB_ISNIL( 1 ) )
   {
      pRng->fSeeded = HB_FALSE;
      hb_nd_rng();
   }
   else
      hb_nd_errArg();
}

/* nd_Rand( [<xShape>] ) -> uniform in [0, 1) */
HB_FUNC( ND_RAND )
{
   double args[ 2 ];

   args[ 0 ] = 0;
   args[ 1 ] = 1;
   hb_nd_sample( 1, s_uniform, args );
}

/* nd_Uniform( <nLow>, <nHigh> [, <xShape>] ) -> uniform in [low, high) */
HB_FUNC( ND_UNIFORM )
{
   if( HB_ISNUM( 1 ) && HB_ISNUM( 2 ) )
   {
      double args[ 2 ];

      args[ 0 ] = hb_parnd( 1 );
      args[ 1 ] = hb_parnd( 2 );
      hb_nd_sample( 3, s_uniform, args );
   }
   else
      hb_nd_errArg();
}

/* nd_RandInt( <nLow>, <nHigh> [, <xShape>] ) -> integers in [low, high] (inclusive) */
HB_FUNC( ND_RANDINT )
{
   if( HB_ISNUM( 1 ) && HB_ISNUM( 2 ) )
   {
      double args[ 2 ];
      double lo = ceil( hb_parnd( 1 ) ), hi = floor( hb_parnd( 2 ) );

      if( hi >= lo && hi - lo < 9007199254740992.0 )
      {
         args[ 0 ] = lo;
         args[ 1 ] = hi - lo + 1;
         hb_nd_sample( 3, s_randint, args );
         return;
      }
   }
   hb_nd_errArg();
}

/* nd_RandN( [<xShape>] ) -> standard normal (mean 0, std 1) */
HB_FUNC( ND_RANDN )
{
   double args[ 2 ];

   args[ 0 ] = 0;
   args[ 1 ] = 1;
   hb_nd_sample( 1, s_normal, args );
}

/* nd_Normal( <nMean>, <nStd> [, <xShape>] ) -> normal distribution */
HB_FUNC( ND_NORMAL )
{
   if( HB_ISNUM( 1 ) && HB_ISNUM( 2 ) && hb_parnd( 2 ) >= 0 )
   {
      double args[ 2 ];

      args[ 0 ] = hb_parnd( 1 );
      args[ 1 ] = hb_parnd( 2 );
      hb_nd_sample( 3, s_normal, args );
   }
   else
      hb_nd_errArg();
}

/* nd_LogNormal( <nMean>, <nSigma> [, <xShape>] ) -> exp( normal( mean, sigma ) ) */
HB_FUNC( ND_LOGNORMAL )
{
   if( HB_ISNUM( 1 ) && HB_ISNUM( 2 ) && hb_parnd( 2 ) >= 0 )
   {
      double args[ 2 ];

      args[ 0 ] = hb_parnd( 1 );
      args[ 1 ] = hb_parnd( 2 );
      hb_nd_sample( 3, s_lognormal, args );
   }
   else
      hb_nd_errArg();
}

/* nd_Exponential( [<nScale>=1] [, <xShape>] ) -> exponential (mean = scale) */
HB_FUNC( ND_EXPONENTIAL )
{
   if( ( HB_ISNIL( 1 ) || ( HB_ISNUM( 1 ) && hb_parnd( 1 ) > 0 ) ) )
   {
      double args[ 1 ];

      args[ 0 ] = HB_ISNUM( 1 ) ? hb_parnd( 1 ) : 1;
      hb_nd_sample( 2, s_exponential, args );
   }
   else
      hb_nd_errArg();
}

/* nd_Gamma( <nShape> [, <nScale>=1] [, <xShape>] ) -> gamma distribution */
HB_FUNC( ND_GAMMA )
{
   if( HB_ISNUM( 1 ) && hb_parnd( 1 ) > 0 &&
       ( HB_ISNIL( 2 ) || ( HB_ISNUM( 2 ) && hb_parnd( 2 ) > 0 ) ) )
   {
      double args[ 2 ];

      args[ 0 ] = hb_parnd( 1 );
      args[ 1 ] = HB_ISNUM( 2 ) ? hb_parnd( 2 ) : 1;
      hb_nd_sample( 3, s_gamma, args );
   }
   else
      hb_nd_errArg();
}

/* nd_Beta( <nA>, <nB> [, <xShape>] ) -> beta distribution in (0, 1) */
HB_FUNC( ND_BETA )
{
   if( HB_ISNUM( 1 ) && HB_ISNUM( 2 ) && hb_parnd( 1 ) > 0 && hb_parnd( 2 ) > 0 )
   {
      double args[ 2 ];

      args[ 0 ] = hb_parnd( 1 );
      args[ 1 ] = hb_parnd( 2 );
      hb_nd_sample( 3, s_beta, args );
   }
   else
      hb_nd_errArg();
}

/* nd_ChiSquare( <nDF> [, <xShape>] ) -> chi-square distribution */
HB_FUNC( ND_CHISQUARE )
{
   if( HB_ISNUM( 1 ) && hb_parnd( 1 ) > 0 )
   {
      double args[ 1 ];

      args[ 0 ] = hb_parnd( 1 );
      hb_nd_sample( 2, s_chisq, args );
   }
   else
      hb_nd_errArg();
}

/* nd_Poisson( <nLambda> [, <xShape>] ) -> Poisson distributed counts */
HB_FUNC( ND_POISSON )
{
   if( HB_ISNUM( 1 ) && hb_parnd( 1 ) >= 0 )
   {
      double args[ 1 ];

      args[ 0 ] = hb_parnd( 1 );
      hb_nd_sample( 2, s_poisson, args );
   }
   else
      hb_nd_errArg();
}

/* nd_Binomial( <nTrials>, <nProbability> [, <xShape>] ) -> successes count */
HB_FUNC( ND_BINOMIAL )
{
   if( HB_ISNUM( 1 ) && HB_ISNUM( 2 ) && hb_parnd( 1 ) >= 0 &&
       hb_parnd( 1 ) == floor( hb_parnd( 1 ) ) &&
       hb_parnd( 2 ) >= 0 && hb_parnd( 2 ) <= 1 )
   {
      double args[ 2 ];

      args[ 0 ] = hb_parnd( 1 );
      args[ 1 ] = hb_parnd( 2 );
      hb_nd_sample( 3, s_binomial, args );
   }
   else
      hb_nd_errArg();
}

/* nd_Permutation( <nCount> | <pND> ) -> <pND>
 * number: random permutation of 1..n; array: copy with rows (first axis)
 * shuffled */
HB_FUNC( ND_PERMUTATION )
{
   PHB_NDARRAY pArr = hb_nd_param( 1 );

   if( pArr || ( HB_ISNUM( 1 ) && hb_parns( 1 ) >= 0 ) )
   {
      PHB_ND_RNG r = hb_nd_rng();
      PHB_ITEM pItem;
      PHB_NDARRAY pRes;
      HB_SIZE nRows, nRow, i;

      if( pArr )
      {
         pRes = hb_nd_new( pArr->iDim, pArr->shape, HB_FALSE, &pItem );
         memcpy( pRes->pData, pArr->pData, pArr->nSize * sizeof( double ) );
         nRows = pArr->shape[ 0 ];
      }
      else
      {
         nRows = ( HB_SIZE ) hb_parns( 1 );
         pRes = hb_nd_new1( nRows, HB_FALSE, &pItem );
         for( i = 0; i < nRows; ++i )
            pRes->pData[ i ] = ( double ) ( i + 1 );
      }
      nRow = nRows ? pRes->nSize / nRows : 0;

      /* Fisher-Yates on rows */
      if( nRows > 1 )
      {
         double * tmp = nRow > 1 ? ( double * ) hb_xgrab( nRow * sizeof( double ) ) : NULL;

         for( i = nRows - 1; i > 0; --i )
         {
            HB_SIZE j = ( HB_SIZE ) hb_nd_below( r, ( HB_U64 ) i + 1 );

            if( j != i )
            {
               if( nRow == 1 )
               {
                  double d = pRes->pData[ i ];
                  pRes->pData[ i ] = pRes->pData[ j ];
                  pRes->pData[ j ] = d;
               }
               else if( tmp )
               {
                  memcpy( tmp, pRes->pData + i * nRow, nRow * sizeof( double ) );
                  memcpy( pRes->pData + i * nRow, pRes->pData + j * nRow, nRow * sizeof( double ) );
                  memcpy( pRes->pData + j * nRow, tmp, nRow * sizeof( double ) );
               }
            }
         }
         if( tmp )
            hb_xfree( tmp );
      }
      hb_itemReturnRelease( pItem );
   }
   else
      hb_nd_errArg();
}

/* nd_Shuffle( <pND> ) -> <pND>  same as nd_Permutation( <pND> ) */
HB_FUNC( ND_SHUFFLE )
{
   HB_FUNC_EXEC( ND_PERMUTATION );
}

/* nd_Choice( <pND1D>|<nCount> [, <xShape>] [, <lReplace>=.T.] [, <pProbabilities>] )
 *    -> <nValue> | <pND>
 * random sample from 1D array (or from 1..n when number is given);
 * probabilities are relative weights (normalized automatically) */
HB_FUNC( ND_CHOICE )
{
   PHB_NDARRAY pSrc = hb_nd_param( 1 );
   PHB_NDARRAY pP = hb_nd_param( 4 );
   HB_BOOL fReplace = HB_ISLOG( 3 ) ? hb_parl( 3 ) : HB_TRUE;
   HB_SIZE nPop = pSrc ? pSrc->nSize : ( HB_ISNUM( 1 ) && hb_parns( 1 ) > 0 ? ( HB_SIZE ) hb_parns( 1 ) : 0 );

   if( nPop && ( ! pSrc || pSrc->iDim == 1 ) &&
       ( HB_ISNIL( 3 ) || HB_ISLOG( 3 ) ) &&
       ( HB_ISNIL( 4 ) || ( pP && pP->nSize == nPop ) ) )
   {
      PHB_ND_RNG r = hb_nd_rng();
      HB_SIZE shape[ HB_ND_MAXDIM ], nCount = 1, i, k;
      int iDim = 0;
      double * w = NULL, dTotal = 0;
      HB_SIZE * idx = NULL;
      double * out;
      PHB_ITEM pItem = NULL;
      PHB_NDARRAY pRes = NULL;
      double dSingle = 0;

      /* output shape */
      if( HB_ISNUM( 2 ) && hb_parns( 2 ) >= 0 )
      {
         shape[ 0 ] = ( HB_SIZE ) hb_parns( 2 );
         iDim = 1;
      }
      else if( HB_ISARRAY( 2 ) )
      {
         PHB_ITEM pShape = hb_param( 2, HB_IT_ARRAY );
         HB_SIZE nDim = hb_arrayLen( pShape );

         if( nDim < 1 || nDim > HB_ND_MAXDIM )
         {
            hb_nd_errArg();
            return;
         }
         for( i = 0; i < nDim; ++i )
         {
            if( hb_arrayGetNS( pShape, i + 1 ) < 0 )
            {
               hb_nd_errArg();
               return;
            }
            shape[ i ] = ( HB_SIZE ) hb_arrayGetNS( pShape, i + 1 );
         }
         iDim = ( int ) nDim;
      }
      else if( ! HB_ISNIL( 2 ) )
      {
         hb_nd_errArg();
         return;
      }
      for( i = 0; i < ( HB_SIZE ) iDim; ++i )
         nCount *= shape[ i ];

      if( ! fReplace && nCount > nPop )
      {
         hb_errRT_BASE_SubstR( EG_ARG, 3012, "sample larger than population", HB_ERR_FUNCNAME, HB_ERR_ARGS_BASEPARAMS );
         return;
      }

      if( pP )
      {
         w = ( double * ) hb_xgrab( nPop * sizeof( double ) );
         for( i = 0; i < nPop; ++i )
         {
            w[ i ] = pP->pData[ i ];
            if( !( w[ i ] >= 0 ) )
            {
               hb_xfree( w );
               hb_errRT_BASE_SubstR( EG_ARG, 3012, "probabilities must be non-negative", HB_ERR_FUNCNAME, HB_ERR_ARGS_BASEPARAMS );
               return;
            }
            dTotal += w[ i ];
         }
         if( dTotal <= 0 )
         {
            hb_xfree( w );
            hb_nd_errArg();
            return;
         }
         if( ! fReplace )
         {
            HB_SIZE nNonZero = 0;

            for( i = 0; i < nPop; ++i )
               if( w[ i ] > 0 )
                  ++nNonZero;
            if( nCount > nNonZero )
            {
               hb_xfree( w );
               hb_errRT_BASE_SubstR( EG_ARG, 3012, "fewer non-zero probabilities than sample size", HB_ERR_FUNCNAME, HB_ERR_ARGS_BASEPARAMS );
               return;
            }
         }
      }
      else if( ! fReplace )
      {
         idx = ( HB_SIZE * ) hb_xgrab( nPop * sizeof( HB_SIZE ) );   /* nPop > 0 */
         for( i = 0; i < nPop; ++i )
            idx[ i ] = i;
      }

      if( iDim )
      {
         pRes = hb_nd_new( iDim, shape, HB_FALSE, &pItem );
         out = pRes->pData;
      }
      else
         out = &dSingle;

      for( k = 0; k < nCount; ++k )
      {
         HB_SIZE nPick;

         if( w )
         {
            /* inverse CDF by linear scan */
            double u = hb_nd_unif( r ) * dTotal, acc = 0;

            nPick = nPop - 1;
            for( i = 0; i < nPop; ++i )
            {
               acc += w[ i ];
               if( u < acc && w[ i ] > 0 )
               {
                  nPick = i;
                  break;
               }
            }
            while( w[ nPick ] <= 0 && nPick > 0 )   /* rounding at the end */
               --nPick;
            if( ! fReplace )
            {
               dTotal -= w[ nPick ];
               w[ nPick ] = 0;
            }
         }
         else if( idx )
         {
            /* partial Fisher-Yates */
            HB_SIZE j = k + ( HB_SIZE ) hb_nd_below( r, ( HB_U64 ) ( nPop - k ) );
            HB_SIZE t = idx[ k ];

            idx[ k ] = idx[ j ];
            idx[ j ] = t;
            nPick = idx[ k ];
         }
         else
            nPick = ( HB_SIZE ) hb_nd_below( r, ( HB_U64 ) nPop );

         out[ k ] = pSrc ? pSrc->pData[ nPick ] : ( double ) ( nPick + 1 );
      }

      if( w )
         hb_xfree( w );
      if( idx )
         hb_xfree( idx );
      if( pItem )
         hb_itemReturnRelease( pItem );
      else
         hb_retnd( dSingle );
   }
   else
      hb_nd_errArg();
}
