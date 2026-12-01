/*
 * hbnumpy - linear algebra (numpy.linalg like functions)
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
 * Self contained implementations (no LAPACK/BLAS), all matrices are
 * row-major doubles:
 *    LU with partial pivoting  - nd_Solve(), nd_Inv(), nd_Det()
 *    Cholesky                  - nd_Cholesky()
 *    Householder QR            - nd_QR()
 *    cyclic Jacobi             - nd_EigH() (symmetric eigenproblem)
 *    one-sided Jacobi SVD      - nd_SVD(), nd_Pinv(), nd_LstSq(),
 *                                nd_MatrixRank(), nd_Cond(), nd_Norm( ,2 )
 * Jacobi methods are slower than LAPACK for big matrices but very
 * accurate and simple; fine for matrices up to a few hundred rows.
 */

#include <math.h>
#include <float.h>
#include <string.h>

#include "hbapi.h"
#include "hbapiitm.h"
#include "hbapierr.h"

#include "hbndarr.h"

#define HB_ND_JACOBI_MAXSWEEP  100

static void hb_nd_errLinAlg( const char * szDesc )
{
   hb_errRT_BASE_SubstR( EG_NUMERR, 3014, szDesc, HB_ERR_FUNCNAME, HB_ERR_ARGS_BASEPARAMS );
}

/* square matrix parameter or NULL */
static PHB_NDARRAY hb_nd_paramSquare( int iParam )
{
   PHB_NDARRAY pArr = hb_nd_param( iParam );

   if( pArr && pArr->iDim == 2 && pArr->shape[ 0 ] == pArr->shape[ 1 ] )
      return pArr;
   return NULL;
}

static PHB_NDARRAY hb_nd_paramMatrix( int iParam )
{
   PHB_NDARRAY pArr = hb_nd_param( iParam );

   if( pArr && pArr->iDim == 2 )
      return pArr;
   return NULL;
}

static double * hb_nd_dup( const double * p, HB_SIZE n )
{
   double * pNew = ( double * ) hb_xgrab( ( n ? n : 1 ) * sizeof( double ) );

   memcpy( pNew, p, n * sizeof( double ) );
   return pNew;
}

/* ------------------------------------------------------------------ */
/* LU decomposition                                                    */
/* ------------------------------------------------------------------ */

/* in place LU with partial pivoting: A = P L U, L unit lower (below diag),
 * U upper (diag and above). piv[i] = original row now at position i.
 * Returns HB_FALSE when exactly singular (zero pivot). */
static HB_BOOL hb_nd_lu( double * a, HB_SIZE n, HB_SIZE * piv, int * piSign )
{
   HB_SIZE i, j, k;
   HB_BOOL fRegular = HB_TRUE;

   *piSign = 1;
   for( i = 0; i < n; ++i )
      piv[ i ] = i;

   for( k = 0; k < n; ++k )
   {
      HB_SIZE p = k;
      double dMax = fabs( a[ k * n + k ] );

      for( i = k + 1; i < n; ++i )
      {
         double d = fabs( a[ i * n + k ] );
         if( d > dMax )
         {
            dMax = d;
            p = i;
         }
      }
      if( dMax == 0 )
      {
         fRegular = HB_FALSE;
         continue;
      }
      if( p != k )
      {
         HB_SIZE t = piv[ p ];
         piv[ p ] = piv[ k ];
         piv[ k ] = t;
         for( j = 0; j < n; ++j )
         {
            double d = a[ k * n + j ];
            a[ k * n + j ] = a[ p * n + j ];
            a[ p * n + j ] = d;
         }
         *piSign = -*piSign;
      }
      for( i = k + 1; i < n; ++i )
      {
         double f = a[ i * n + k ] /= a[ k * n + k ];

         if( f != 0 )
            for( j = k + 1; j < n; ++j )
               a[ i * n + j ] -= f * a[ k * n + j ];
      }
   }
   return fRegular;
}

/* solve LU x = P b for nRhs right hand side columns stored row-major in
 * b (n x nRhs); result written to x (n x nRhs) */
static void hb_nd_luSolve( const double * lu, const HB_SIZE * piv, HB_SIZE n,
                           const double * b, double * x, HB_SIZE nRhs )
{
   HB_SIZE i, j, c;

   for( i = 0; i < n; ++i )
      for( c = 0; c < nRhs; ++c )
         x[ i * nRhs + c ] = b[ piv[ i ] * nRhs + c ];

   /* forward: L y = Pb */
   for( i = 0; i < n; ++i )
      for( j = 0; j < i; ++j )
      {
         double f = lu[ i * n + j ];
         if( f != 0 )
            for( c = 0; c < nRhs; ++c )
               x[ i * nRhs + c ] -= f * x[ j * nRhs + c ];
      }

   /* backward: U x = y */
   for( i = n; i-- > 0; )
   {
      for( j = i + 1; j < n; ++j )
      {
         double f = lu[ i * n + j ];
         if( f != 0 )
            for( c = 0; c < nRhs; ++c )
               x[ i * nRhs + c ] -= f * x[ j * nRhs + c ];
      }
      for( c = 0; c < nRhs; ++c )
         x[ i * nRhs + c ] /= lu[ i * n + i ];
   }
}

/* nd_Det( <pSquareMatrix> ) -> <nDeterminant> */
HB_FUNC( ND_DET )
{
   PHB_NDARRAY pA = hb_nd_paramSquare( 1 );

   if( pA )
   {
      HB_SIZE n = pA->shape[ 0 ], i;
      double * lu = hb_nd_dup( pA->pData, pA->nSize );
      HB_SIZE * piv = ( HB_SIZE * ) hb_xgrab( ( n ? n : 1 ) * sizeof( HB_SIZE ) );
      int iSign;
      double d = 0;

      if( hb_nd_lu( lu, n, piv, &iSign ) )
      {
         d = iSign;
         for( i = 0; i < n; ++i )
            d *= lu[ i * n + i ];
      }
      hb_xfree( piv );
      hb_xfree( lu );
      hb_retnd( d );
   }
   else
      hb_nd_errArg();
}

/* nd_Solve( <pA>, <pB> ) -> <pX>   solves A x = B
 * A square (n,n), B vector (n) or matrix (n,k); RTE for singular A */
HB_FUNC( ND_SOLVE )
{
   PHB_NDARRAY pA = hb_nd_paramSquare( 1 );
   PHB_NDARRAY pB = hb_nd_param( 2 );

   if( pA && pB && pB->iDim <= 2 && pB->shape[ 0 ] == pA->shape[ 0 ] )
   {
      HB_SIZE n = pA->shape[ 0 ];
      HB_SIZE nRhs = pB->iDim == 2 ? pB->shape[ 1 ] : 1;
      double * lu = hb_nd_dup( pA->pData, pA->nSize );
      HB_SIZE * piv = ( HB_SIZE * ) hb_xgrab( ( n ? n : 1 ) * sizeof( HB_SIZE ) );
      int iSign;

      if( hb_nd_lu( lu, n, piv, &iSign ) )
      {
         PHB_ITEM pItem;
         PHB_NDARRAY pX = hb_nd_new( pB->iDim, pB->shape, HB_FALSE, &pItem );

         hb_nd_luSolve( lu, piv, n, pB->pData, pX->pData, nRhs );
         hb_itemReturnRelease( pItem );
      }
      else
         hb_nd_errLinAlg( "singular matrix" );
      hb_xfree( piv );
      hb_xfree( lu );
   }
   else
      hb_nd_errArg();
}

/* inverse into pre-allocated buffer, HB_FALSE if singular */
static HB_BOOL hb_nd_invert( const double * a, HB_SIZE n, double * pInv )
{
   double * lu = hb_nd_dup( a, n * n );
   double * id = ( double * ) hb_xgrabz( ( n ? n * n : 1 ) * sizeof( double ) );
   HB_SIZE * piv = ( HB_SIZE * ) hb_xgrab( ( n ? n : 1 ) * sizeof( HB_SIZE ) );
   HB_BOOL fOK;
   HB_SIZE i;
   int iSign;

   for( i = 0; i < n; ++i )
      id[ i * n + i ] = 1;
   fOK = hb_nd_lu( lu, n, piv, &iSign );
   if( fOK )
      hb_nd_luSolve( lu, piv, n, id, pInv, n );
   hb_xfree( piv );
   hb_xfree( id );
   hb_xfree( lu );
   return fOK;
}

/* nd_Inv( <pSquareMatrix> ) -> <pInverse>  RTE for singular matrix */
HB_FUNC( ND_INV )
{
   PHB_NDARRAY pA = hb_nd_paramSquare( 1 );

   if( pA )
   {
      PHB_ITEM pItem;
      PHB_NDARRAY pR = hb_nd_new( 2, pA->shape, HB_FALSE, &pItem );

      if( hb_nd_invert( pA->pData, pA->shape[ 0 ], pR->pData ) )
         hb_itemReturnRelease( pItem );
      else
      {
         hb_itemRelease( pItem );
         hb_nd_errLinAlg( "singular matrix" );
      }
   }
   else
      hb_nd_errArg();
}

static void hb_nd_matmulSq( const double * a, const double * b, double * r, HB_SIZE n )
{
   HB_SIZE i, j, k;

   memset( r, 0, n * n * sizeof( double ) );
   for( i = 0; i < n; ++i )
      for( k = 0; k < n; ++k )
      {
         double aik = a[ i * n + k ];
         if( aik != 0 )
            for( j = 0; j < n; ++j )
               r[ i * n + j ] += aik * b[ k * n + j ];
      }
}

/* nd_MatrixPower( <pSquareMatrix>, <nPower> ) -> <pND>
 * negative power uses the inverse, 0 gives identity */
HB_FUNC( ND_MATRIXPOWER )
{
   PHB_NDARRAY pA = hb_nd_paramSquare( 1 );

   if( pA && HB_ISNUM( 2 ) )
   {
      HB_SIZE n = pA->shape[ 0 ], i, nN = n ? n * n : 1;
      HB_MAXINT nPow = hb_parnint( 2 );
      PHB_ITEM pItem;
      PHB_NDARRAY pR = hb_nd_new( 2, pA->shape, HB_TRUE, &pItem );
      double * base = ( double * ) hb_xgrab( nN * sizeof( double ) );
      double * tmp = ( double * ) hb_xgrab( nN * sizeof( double ) );
      HB_BOOL fOK = HB_TRUE;

      if( nPow < 0 )
      {
         fOK = hb_nd_invert( pA->pData, n, base );
         nPow = -nPow;
      }
      else
         memcpy( base, pA->pData, n * n * sizeof( double ) );

      for( i = 0; i < n; ++i )
         pR->pData[ i * n + i ] = 1;

      /* binary exponentiation */
      while( fOK && nPow > 0 )
      {
         if( nPow & 1 )
         {
            hb_nd_matmulSq( pR->pData, base, tmp, n );
            memcpy( pR->pData, tmp, n * n * sizeof( double ) );
         }
         nPow >>= 1;
         if( nPow )
         {
            hb_nd_matmulSq( base, base, tmp, n );
            memcpy( base, tmp, n * n * sizeof( double ) );
         }
      }
      hb_xfree( tmp );
      hb_xfree( base );
      if( fOK )
         hb_itemReturnRelease( pItem );
      else
      {
         hb_itemRelease( pItem );
         hb_nd_errLinAlg( "singular matrix" );
      }
   }
   else
      hb_nd_errArg();
}

/* nd_LU( <pSquareMatrix> ) -> { <pP>, <pL>, <pU> }  with A = P @ L @ U */
HB_FUNC( ND_LU )
{
   PHB_NDARRAY pA = hb_nd_paramSquare( 1 );

   if( pA )
   {
      HB_SIZE n = pA->shape[ 0 ], i, j;
      double * lu = hb_nd_dup( pA->pData, pA->nSize );
      HB_SIZE * piv = ( HB_SIZE * ) hb_xgrab( ( n ? n : 1 ) * sizeof( HB_SIZE ) );
      PHB_ITEM pP, pL, pU, pRet;
      PHB_NDARRAY aP, aL, aU;
      int iSign;

      hb_nd_lu( lu, n, piv, &iSign );   /* singular matrix still has LU */
      aP = hb_nd_new( 2, pA->shape, HB_TRUE, &pP );
      aL = hb_nd_new( 2, pA->shape, HB_TRUE, &pL );
      aU = hb_nd_new( 2, pA->shape, HB_TRUE, &pU );
      for( i = 0; i < n; ++i )
      {
         aP->pData[ piv[ i ] * n + i ] = 1;   /* row i of PA = row piv[i] of A */
         for( j = 0; j < n; ++j )
         {
            if( j < i )
               aL->pData[ i * n + j ] = lu[ i * n + j ];
            else
               aU->pData[ i * n + j ] = lu[ i * n + j ];
         }
         aL->pData[ i * n + i ] = 1;
      }
      hb_xfree( piv );
      hb_xfree( lu );

      pRet = hb_itemArrayNew( 3 );
      hb_arraySetForward( pRet, 1, pP );
      hb_arraySetForward( pRet, 2, pL );
      hb_arraySetForward( pRet, 3, pU );
      hb_itemRelease( pP );
      hb_itemRelease( pL );
      hb_itemRelease( pU );
      hb_itemReturnRelease( pRet );
   }
   else
      hb_nd_errArg();
}

/* ------------------------------------------------------------------ */
/* Cholesky                                                            */
/* ------------------------------------------------------------------ */

/* nd_Cholesky( <pSymPosDefMatrix> ) -> <pL>  with A = L @ L^T
 * RTE when matrix is not positive definite (uses lower triangle) */
HB_FUNC( ND_CHOLESKY )
{
   PHB_NDARRAY pA = hb_nd_paramSquare( 1 );

   if( pA )
   {
      HB_SIZE n = pA->shape[ 0 ], i, j, k;
      PHB_ITEM pItem;
      PHB_NDARRAY pL = hb_nd_new( 2, pA->shape, HB_TRUE, &pItem );
      const double * a = pA->pData;
      double * l = pL->pData;

      for( j = 0; j < n; ++j )
      {
         double d = a[ j * n + j ];

         for( k = 0; k < j; ++k )
            d -= l[ j * n + k ] * l[ j * n + k ];
         if( d <= 0 )
         {
            hb_itemRelease( pItem );
            hb_nd_errLinAlg( "matrix is not positive definite" );
            return;
         }
         d = sqrt( d );
         l[ j * n + j ] = d;
         for( i = j + 1; i < n; ++i )
         {
            double s = a[ i * n + j ];

            for( k = 0; k < j; ++k )
               s -= l[ i * n + k ] * l[ j * n + k ];
            l[ i * n + j ] = s / d;
         }
      }
      hb_itemReturnRelease( pItem );
   }
   else
      hb_nd_errArg();
}

/* ------------------------------------------------------------------ */
/* QR (Householder), reduced form like NumPy default                   */
/* ------------------------------------------------------------------ */

/* nd_QR( <pMatrix(m,n)> ) -> { <pQ(m,k)>, <pR(k,n)> }, k = min(m,n), A = Q @ R */
HB_FUNC( ND_QR )
{
   PHB_NDARRAY pA = hb_nd_paramMatrix( 1 );

   if( pA )
   {
      HB_SIZE m = pA->shape[ 0 ], n = pA->shape[ 1 ], k = m < n ? m : n;
      HB_SIZE i, j, c;
      double * r = hb_nd_dup( pA->pData, pA->nSize );                     /* m x n */
      double * q = ( double * ) hb_xgrabz( ( m ? m * m : 1 ) * sizeof( double ) ); /* m x m */
      double * v = ( double * ) hb_xgrab( ( m ? m : 1 ) * sizeof( double ) );
      PHB_ITEM pQi, pRi, pRet;
      PHB_NDARRAY aQ, aR;

      for( i = 0; i < m; ++i )
         q[ i * m + i ] = 1;

      for( c = 0; c < k; ++c )
      {
         double dNorm = 0, dAlpha, dVV = 0;

         for( i = c; i < m; ++i )
            dNorm += r[ i * n + c ] * r[ i * n + c ];
         dNorm = sqrt( dNorm );
         if( dNorm == 0 )
            continue;
         dAlpha = r[ c * n + c ] > 0 ? -dNorm : dNorm;
         for( i = c; i < m; ++i )
            v[ i ] = r[ i * n + c ];
         v[ c ] -= dAlpha;
         for( i = c; i < m; ++i )
            dVV += v[ i ] * v[ i ];
         if( dVV == 0 )
            continue;

         /* R = H R  (H = I - 2 v v^T / v^T v) */
         for( j = c; j < n; ++j )
         {
            double s = 0;
            for( i = c; i < m; ++i )
               s += v[ i ] * r[ i * n + j ];
            s = 2 * s / dVV;
            for( i = c; i < m; ++i )
               r[ i * n + j ] -= s * v[ i ];
         }
         /* Q = Q H */
         for( i = 0; i < m; ++i )
         {
            double s = 0;
            for( j = c; j < m; ++j )
               s += q[ i * m + j ] * v[ j ];
            s = 2 * s / dVV;
            for( j = c; j < m; ++j )
               q[ i * m + j ] -= s * v[ j ];
         }
      }

      aQ = hb_nd_new2( m, k, HB_FALSE, &pQi );
      aR = hb_nd_new2( k, n, HB_TRUE, &pRi );
      for( i = 0; i < m; ++i )
         for( j = 0; j < k; ++j )
            aQ->pData[ i * k + j ] = q[ i * m + j ];
      for( i = 0; i < k; ++i )
         for( j = i; j < n; ++j )
            aR->pData[ i * n + j ] = r[ i * n + j ];

      hb_xfree( v );
      hb_xfree( q );
      hb_xfree( r );

      pRet = hb_itemArrayNew( 2 );
      hb_arraySetForward( pRet, 1, pQi );
      hb_arraySetForward( pRet, 2, pRi );
      hb_itemRelease( pQi );
      hb_itemRelease( pRi );
      hb_itemReturnRelease( pRet );
   }
   else
      hb_nd_errArg();
}

/* ------------------------------------------------------------------ */
/* symmetric eigenproblem - cyclic Jacobi                              */
/* ------------------------------------------------------------------ */

/* a: n x n symmetric (destroyed), w: eigenvalues, v: eigenvectors in
 * columns (n x n); sorted ascending like NumPy eigh */
static void hb_nd_jacobiEig( double * a, HB_SIZE n, double * w, double * v )
{
   HB_SIZE i, j, p, q;
   int iSweep;

   memset( v, 0, n * n * sizeof( double ) );
   for( i = 0; i < n; ++i )
      v[ i * n + i ] = 1;

   for( iSweep = 0; iSweep < HB_ND_JACOBI_MAXSWEEP; ++iSweep )
   {
      double dOff = 0, dDiag = 0;

      for( p = 0; p < n; ++p )
      {
         dDiag += a[ p * n + p ] * a[ p * n + p ];
         for( q = p + 1; q < n; ++q )
            dOff += a[ p * n + q ] * a[ p * n + q ];
      }
      if( dOff <= DBL_EPSILON * DBL_EPSILON * dDiag || dOff == 0 )
         break;

      for( p = 0; p < n; ++p )
      {
         for( q = p + 1; q < n; ++q )
         {
            double apq = a[ p * n + q ], theta, t, c, s;

            if( apq == 0 )
               continue;
            theta = ( a[ q * n + q ] - a[ p * n + p ] ) / ( 2 * apq );
            t = ( theta >= 0 ? 1.0 : -1.0 ) / ( fabs( theta ) + sqrt( theta * theta + 1 ) );
            c = 1 / sqrt( t * t + 1 );
            s = t * c;

            /* A = J^T A J */
            for( i = 0; i < n; ++i )
            {
               double aip = a[ i * n + p ], aiq = a[ i * n + q ];
               a[ i * n + p ] = c * aip - s * aiq;
               a[ i * n + q ] = s * aip + c * aiq;
            }
            for( j = 0; j < n; ++j )
            {
               double apj = a[ p * n + j ], aqj = a[ q * n + j ];
               a[ p * n + j ] = c * apj - s * aqj;
               a[ q * n + j ] = s * apj + c * aqj;
            }
            /* V = V J */
            for( i = 0; i < n; ++i )
            {
               double vip = v[ i * n + p ], viq = v[ i * n + q ];
               v[ i * n + p ] = c * vip - s * viq;
               v[ i * n + q ] = s * vip + c * viq;
            }
         }
      }
   }

   for( i = 0; i < n; ++i )
      w[ i ] = a[ i * n + i ];

   /* selection sort ascending, swap eigenvector columns */
   for( i = 0; i + 1 < n; ++i )
   {
      HB_SIZE m = i;
      for( j = i + 1; j < n; ++j )
         if( w[ j ] < w[ m ] )
            m = j;
      if( m != i )
      {
         double d = w[ i ];
         w[ i ] = w[ m ];
         w[ m ] = d;
         for( j = 0; j < n; ++j )
         {
            d = v[ j * n + i ];
            v[ j * n + i ] = v[ j * n + m ];
            v[ j * n + m ] = d;
         }
      }
   }
}

/* symmetric copy from lower triangle (like NumPy eigh UPLO='L') */
static double * hb_nd_symLower( const HB_NDARRAY * pA )
{
   HB_SIZE n = pA->shape[ 0 ], i, j;
   double * a = ( double * ) hb_xgrab( ( n ? n * n : 1 ) * sizeof( double ) );

   for( i = 0; i < n; ++i )
      for( j = 0; j <= i; ++j )
         a[ i * n + j ] = a[ j * n + i ] = pA->pData[ i * n + j ];
   return a;
}

/* nd_EigH( <pSymmetricMatrix> ) -> { <pEigenvalues>, <pEigenvectors> }
 * eigenvalues ascending, eigenvectors are columns (A @ v = w * v) */
HB_FUNC( ND_EIGH )
{
   PHB_NDARRAY pA = hb_nd_paramSquare( 1 );

   if( pA )
   {
      HB_SIZE n = pA->shape[ 0 ];
      double * a = hb_nd_symLower( pA );
      PHB_ITEM pW, pV, pRet;
      PHB_NDARRAY aW = hb_nd_new1( n, HB_FALSE, &pW );
      PHB_NDARRAY aV = hb_nd_new( 2, pA->shape, HB_FALSE, &pV );

      hb_nd_jacobiEig( a, n, aW->pData, aV->pData );
      hb_xfree( a );

      pRet = hb_itemArrayNew( 2 );
      hb_arraySetForward( pRet, 1, pW );
      hb_arraySetForward( pRet, 2, pV );
      hb_itemRelease( pW );
      hb_itemRelease( pV );
      hb_itemReturnRelease( pRet );
   }
   else
      hb_nd_errArg();
}

/* nd_EigValsH( <pSymmetricMatrix> ) -> <pEigenvalues>  (ascending) */
HB_FUNC( ND_EIGVALSH )
{
   PHB_NDARRAY pA = hb_nd_paramSquare( 1 );

   if( pA )
   {
      HB_SIZE n = pA->shape[ 0 ];
      double * a = hb_nd_symLower( pA );
      double * v = ( double * ) hb_xgrab( ( n ? n * n : 1 ) * sizeof( double ) );
      PHB_ITEM pW;
      PHB_NDARRAY aW = hb_nd_new1( n, HB_FALSE, &pW );

      hb_nd_jacobiEig( a, n, aW->pData, v );
      hb_xfree( v );
      hb_xfree( a );
      hb_itemReturnRelease( pW );
   }
   else
      hb_nd_errArg();
}

/* ------------------------------------------------------------------ */
/* SVD - one-sided Jacobi (Hestenes)                                   */
/* ------------------------------------------------------------------ */

/* reduced SVD of a (m x n): u (m x k), s (k), vt (k x n), k = min(m,n)
 * singular values descending */
static void hb_nd_svd( const double * a, HB_SIZE m, HB_SIZE n,
                       double * u, double * s, double * vt )
{
   HB_BOOL fTrans = m < n;
   HB_SIZE rows = fTrans ? n : m, cols = fTrans ? m : n;   /* rows >= cols */
   double * w = ( double * ) hb_xgrab( ( rows && cols ? rows * cols : 1 ) * sizeof( double ) );
   double * v = ( double * ) hb_xgrabz( ( cols ? cols * cols : 1 ) * sizeof( double ) );
   HB_SIZE * ord = ( HB_SIZE * ) hb_xgrab( ( cols ? cols : 1 ) * sizeof( HB_SIZE ) );
   HB_SIZE i, j, p, q;
   int iSweep;

   /* w = a or a^T so that w has more rows than columns */
   for( i = 0; i < rows; ++i )
      for( j = 0; j < cols; ++j )
         w[ i * cols + j ] = fTrans ? a[ j * n + i ] : a[ i * n + j ];
   for( i = 0; i < cols; ++i )
      v[ i * cols + i ] = 1;

   for( iSweep = 0; iSweep < HB_ND_JACOBI_MAXSWEEP; ++iSweep )
   {
      HB_BOOL fRotated = HB_FALSE;

      for( p = 0; p < cols; ++p )
      {
         for( q = p + 1; q < cols; ++q )
         {
            double alpha = 0, beta = 0, gamma = 0, zeta, t, c, sn;

            for( i = 0; i < rows; ++i )
            {
               double wp = w[ i * cols + p ], wq = w[ i * cols + q ];
               alpha += wp * wp;
               beta  += wq * wq;
               gamma += wp * wq;
            }
            if( gamma == 0 || fabs( gamma ) <= DBL_EPSILON * sqrt( alpha * beta ) )
               continue;
            fRotated = HB_TRUE;
            zeta = ( beta - alpha ) / ( 2 * gamma );
            t = ( zeta >= 0 ? 1.0 : -1.0 ) / ( fabs( zeta ) + sqrt( 1 + zeta * zeta ) );
            c = 1 / sqrt( 1 + t * t );
            sn = c * t;
            for( i = 0; i < rows; ++i )
            {
               double wp = w[ i * cols + p ], wq = w[ i * cols + q ];
               w[ i * cols + p ] = c * wp - sn * wq;
               w[ i * cols + q ] = sn * wp + c * wq;
            }
            for( i = 0; i < cols; ++i )
            {
               double vp = v[ i * cols + p ], vq = v[ i * cols + q ];
               v[ i * cols + p ] = c * vp - sn * vq;
               v[ i * cols + q ] = sn * vp + c * vq;
            }
         }
      }
      if( ! fRotated )
         break;
   }

   /* singular values = column norms of w; order descending */
   for( j = 0; j < cols; ++j )
   {
      double d = 0;
      for( i = 0; i < rows; ++i )
         d += w[ i * cols + j ] * w[ i * cols + j ];
      s[ j ] = sqrt( d );
      ord[ j ] = j;
   }
   for( i = 0; i + 1 < cols; ++i )
   {
      HB_SIZE mx = i;
      for( j = i + 1; j < cols; ++j )
         if( s[ ord[ j ] ] > s[ ord[ mx ] ] )
            mx = j;
      if( mx != i )
      {
         HB_SIZE t = ord[ i ];
         ord[ i ] = ord[ mx ];
         ord[ mx ] = t;
      }
   }

   /* left vectors U' = w / s (rows x cols), right vectors V (cols x cols)
    * a = U' S V^T; for transposed case a = V S U'^T */
   for( j = 0; j < cols; ++j )
   {
      HB_SIZE oj = ord[ j ];
      double sj = s[ oj ];

      for( i = 0; i < rows; ++i )
      {
         double d = sj > 0 ? w[ i * cols + oj ] / sj : 0;
         if( fTrans )
            vt[ j * n + i ] = d;          /* vt: k x n, k = cols, n = rows */
         else
            u[ i * cols + j ] = d;        /* u: m x k */
      }
      for( i = 0; i < cols; ++i )
      {
         double d = v[ i * cols + oj ];
         if( fTrans )
            u[ i * cols + j ] = d;        /* u: m x k, m = cols */
         else
            vt[ j * n + i ] = d;          /* vt: k x n, n = cols */
      }
   }
   /* reorder s */
   for( j = 0; j < cols; ++j )
      w[ j ] = s[ ord[ j ] ];
   memcpy( s, w, cols * sizeof( double ) );

   hb_xfree( ord );
   hb_xfree( v );
   hb_xfree( w );
}

/* nd_SVD( <pMatrix(m,n)> ) -> { <pU(m,k)>, <pS(k)>, <pVt(k,n)> }
 * reduced SVD (NumPy full_matrices=False), A = U @ diag(S) @ Vt,
 * singular values descending */
HB_FUNC( ND_SVD )
{
   PHB_NDARRAY pA = hb_nd_paramMatrix( 1 );

   if( pA )
   {
      HB_SIZE m = pA->shape[ 0 ], n = pA->shape[ 1 ], k = m < n ? m : n;
      PHB_ITEM pU, pS, pVt, pRet;
      PHB_NDARRAY aU = hb_nd_new2( m, k, HB_FALSE, &pU );
      PHB_NDARRAY aS = hb_nd_new1( k, HB_FALSE, &pS );
      PHB_NDARRAY aVt = hb_nd_new2( k, n, HB_FALSE, &pVt );

      hb_nd_svd( pA->pData, m, n, aU->pData, aS->pData, aVt->pData );

      pRet = hb_itemArrayNew( 3 );
      hb_arraySetForward( pRet, 1, pU );
      hb_arraySetForward( pRet, 2, pS );
      hb_arraySetForward( pRet, 3, pVt );
      hb_itemRelease( pU );
      hb_itemRelease( pS );
      hb_itemRelease( pVt );
      hb_itemReturnRelease( pRet );
   }
   else
      hb_nd_errArg();
}

/* singular values only (descending), caller frees */
static double * hb_nd_singularValues( const HB_NDARRAY * pA, HB_SIZE * pnK )
{
   HB_SIZE m = pA->shape[ 0 ], n = pA->shape[ 1 ], k = m < n ? m : n;
   double * u = ( double * ) hb_xgrab( ( m && k ? m * k : 1 ) * sizeof( double ) );
   double * vt = ( double * ) hb_xgrab( ( k && n ? k * n : 1 ) * sizeof( double ) );
   double * s = ( double * ) hb_xgrab( ( k ? k : 1 ) * sizeof( double ) );

   hb_nd_svd( pA->pData, m, n, u, s, vt );
   hb_xfree( vt );
   hb_xfree( u );
   *pnK = k;
   return s;
}

/* nd_MatrixRank( <pMatrix> [, <nTol>] ) -> <nRank>
 * default tol = S.max() * max(m,n) * eps (NumPy default) */
HB_FUNC( ND_MATRIXRANK )
{
   PHB_NDARRAY pA = hb_nd_paramMatrix( 1 );

   if( pA && ( HB_ISNIL( 2 ) || HB_ISNUM( 2 ) ) )
   {
      HB_SIZE k, i, nRank = 0;
      double * s = hb_nd_singularValues( pA, &k );
      double dTol;

      if( HB_ISNUM( 2 ) )
         dTol = hb_parnd( 2 );
      else
         dTol = ( k ? s[ 0 ] : 0 ) * ( double ) HB_MAX( pA->shape[ 0 ], pA->shape[ 1 ] ) * DBL_EPSILON;
      for( i = 0; i < k; ++i )
         if( s[ i ] > dTol )
            ++nRank;
      hb_xfree( s );
      hb_retns( ( HB_ISIZ ) nRank );
   }
   else
      hb_nd_errArg();
}

/* nd_Cond( <pMatrix> ) -> <nConditionNumber>  (2-norm, S.max() / S.min()) */
HB_FUNC( ND_COND )
{
   PHB_NDARRAY pA = hb_nd_paramMatrix( 1 );

   if( pA )
   {
      HB_SIZE k;
      double * s = hb_nd_singularValues( pA, &k );
      double d = 0;

      if( k )
      {
         d = s[ k - 1 ] == 0 ? HUGE_VAL : s[ 0 ] / s[ k - 1 ];
      }
      hb_xfree( s );
      hb_retnd( d );
   }
   else
      hb_nd_errArg();
}

/* pseudo inverse into new item (n x m), rcond relative to largest s */
static PHB_ITEM hb_nd_pinvItem( const HB_NDARRAY * pA, double dRCond )
{
   HB_SIZE m = pA->shape[ 0 ], n = pA->shape[ 1 ], k = m < n ? m : n, i, j, l;
   double * u = ( double * ) hb_xgrab( ( m && k ? m * k : 1 ) * sizeof( double ) );
   double * vt = ( double * ) hb_xgrab( ( k && n ? k * n : 1 ) * sizeof( double ) );
   double * s = ( double * ) hb_xgrab( ( k ? k : 1 ) * sizeof( double ) );
   PHB_ITEM pItem;
   PHB_NDARRAY pR = hb_nd_new2( n, m, HB_TRUE, &pItem );
   double dCut;

   hb_nd_svd( pA->pData, m, n, u, s, vt );
   dCut = k ? dRCond * s[ 0 ] : 0;
   /* pinv = V diag(1/s) U^T :  r[i][j] = sum_l vt[l][i] * u[j][l] / s[l] */
   for( l = 0; l < k; ++l )
   {
      double sl;

      if( s[ l ] <= dCut || s[ l ] == 0 )
         continue;
      sl = 1 / s[ l ];
      for( i = 0; i < n; ++i )
      {
         double f = vt[ l * n + i ] * sl;
         if( f != 0 )
            for( j = 0; j < m; ++j )
               pR->pData[ i * m + j ] += f * u[ j * k + l ];
      }
   }
   hb_xfree( s );
   hb_xfree( vt );
   hb_xfree( u );
   return pItem;
}

/* nd_Pinv( <pMatrix> [, <nRCond>=1e-15] ) -> <pPseudoInverse> */
HB_FUNC( ND_PINV )
{
   PHB_NDARRAY pA = hb_nd_paramMatrix( 1 );

   if( pA && ( HB_ISNIL( 2 ) || HB_ISNUM( 2 ) ) )
      hb_itemReturnRelease( hb_nd_pinvItem( pA, HB_ISNUM( 2 ) ? hb_parnd( 2 ) : 1e-15 ) );
   else
      hb_nd_errArg();
}

/* nd_LstSq( <pA(m,n)>, <pB(m)|(m,k)> [, <nRCond>] ) -> <pX>
 * least squares solution minimizing ||A x - B|| (x = pinv(A) @ B) */
HB_FUNC( ND_LSTSQ )
{
   PHB_NDARRAY pA = hb_nd_paramMatrix( 1 );
   PHB_NDARRAY pB = hb_nd_param( 2 );

   if( pA && pB && pB->iDim <= 2 && pB->shape[ 0 ] == pA->shape[ 0 ] &&
       ( HB_ISNIL( 3 ) || HB_ISNUM( 3 ) ) )
   {
      double dRCond = HB_ISNUM( 3 ) ? hb_parnd( 3 ) :
                      DBL_EPSILON * ( double ) HB_MAX( pA->shape[ 0 ], pA->shape[ 1 ] );
      PHB_ITEM pPinv = hb_nd_pinvItem( pA, dRCond );
      /* item created by hb_nd_new(): GC pointer to PHB_NDARRAY */
      PHB_NDARRAY aP = *( ( PHB_NDARRAY * ) hb_itemGetPtr( pPinv ) );
      HB_SIZE n = pA->shape[ 1 ], m = pA->shape[ 0 ];
      HB_SIZE nRhs = pB->iDim == 2 ? pB->shape[ 1 ] : 1, i, j, c;
      HB_SIZE shape[ 2 ];
      PHB_ITEM pItem;
      PHB_NDARRAY pX;

      shape[ 0 ] = n;
      shape[ 1 ] = nRhs;
      pX = hb_nd_new( pB->iDim, shape, HB_TRUE, &pItem );
      for( i = 0; i < n; ++i )
         for( j = 0; j < m; ++j )
         {
            double f = aP->pData[ i * m + j ];
            if( f != 0 )
               for( c = 0; c < nRhs; ++c )
                  pX->pData[ i * nRhs + c ] += f * pB->pData[ j * nRhs + c ];
         }
      hb_itemRelease( pPinv );
      hb_itemReturnRelease( pItem );
   }
   else
      hb_nd_errArg();
}

/* ------------------------------------------------------------------ */
/* norms and simple matrix helpers                                     */
/* ------------------------------------------------------------------ */

/* nd_Norm( <pND> [, <xOrd>] ) -> <nNorm>
 * vector: default 2 (euclidean), <nP> for p-norm, "inf" max abs, "-inf" min abs
 * matrix: default "fro" (Frobenius), 1 max column sum, "inf" max row sum,
 *         2 largest singular value, "nuc" sum of singular values */
HB_FUNC( ND_NORM )
{
   PHB_NDARRAY pA = hb_nd_param( 1 );

   if( pA && ( HB_ISNIL( 2 ) || HB_ISNUM( 2 ) || HB_ISCHAR( 2 ) ) )
   {
      const char * szOrd = hb_parc( 2 );
      double dOrd = hb_parnd( 2 ), d = 0;
      HB_SIZE i, j;
      const double * a = pA->pData;

      if( pA->iDim == 1 || ( HB_ISNIL( 2 ) && pA->iDim != 2 ) ||
          ( szOrd && hb_stricmp( szOrd, "fro" ) == 0 ) ||
          ( HB_ISNIL( 2 ) && pA->iDim == 2 ) )
      {
         /* vector norms on flattened data; matrix default = Frobenius */
         if( szOrd && hb_stricmp( szOrd, "inf" ) == 0 )
         {
            for( i = 0; i < pA->nSize; ++i )
               if( fabs( a[ i ] ) > d )
                  d = fabs( a[ i ] );
         }
         else if( szOrd && hb_stricmp( szOrd, "-inf" ) == 0 )
         {
            d = pA->nSize ? fabs( a[ 0 ] ) : 0;
            for( i = 1; i < pA->nSize; ++i )
               if( fabs( a[ i ] ) < d )
                  d = fabs( a[ i ] );
         }
         else if( szOrd && hb_stricmp( szOrd, "fro" ) != 0 )
         {
            hb_nd_errArg();
            return;
         }
         else if( HB_ISNUM( 2 ) && dOrd != 2 )
         {
            if( dOrd == 0 )
            {
               for( i = 0; i < pA->nSize; ++i )
                  if( a[ i ] != 0 )
                     d += 1;
            }
            else
            {
               for( i = 0; i < pA->nSize; ++i )
                  d += pow( fabs( a[ i ] ), dOrd );
               d = pow( d, 1 / dOrd );
            }
         }
         else
         {
            /* scaled sum of squares to avoid overflow */
            double dScale = 0, dSum = 1;

            for( i = 0; i < pA->nSize; ++i )
            {
               if( a[ i ] != 0 )
               {
                  double x = fabs( a[ i ] );
                  if( dScale < x )
                  {
                     dSum = 1 + dSum * ( dScale / x ) * ( dScale / x );
                     dScale = x;
                  }
                  else
                     dSum += ( x / dScale ) * ( x / dScale );
               }
            }
            d = dScale * sqrt( dSum );
         }
         hb_retnd( d );
      }
      else if( pA->iDim == 2 )
      {
         HB_SIZE m = pA->shape[ 0 ], n = pA->shape[ 1 ];

         if( szOrd && hb_stricmp( szOrd, "inf" ) == 0 )
         {
            for( i = 0; i < m; ++i )
            {
               double s = 0;
               for( j = 0; j < n; ++j )
                  s += fabs( a[ i * n + j ] );
               if( s > d )
                  d = s;
            }
         }
         else if( HB_ISNUM( 2 ) && dOrd == 1 )
         {
            for( j = 0; j < n; ++j )
            {
               double s = 0;
               for( i = 0; i < m; ++i )
                  s += fabs( a[ i * n + j ] );
               if( s > d )
                  d = s;
            }
         }
         else if( ( HB_ISNUM( 2 ) && dOrd == 2 ) || ( szOrd && hb_stricmp( szOrd, "nuc" ) == 0 ) )
         {
            HB_SIZE k;
            double * s = hb_nd_singularValues( pA, &k );

            if( szOrd )
               for( i = 0; i < k; ++i )
                  d += s[ i ];
            else
               d = k ? s[ 0 ] : 0;
            hb_xfree( s );
         }
         else
         {
            hb_nd_errArg();
            return;
         }
         hb_retnd( d );
      }
      else
         hb_nd_errArg();
   }
   else
      hb_nd_errArg();
}

/* nd_Trace( <pMatrix> ) -> <nSumOfDiagonal> */
HB_FUNC( ND_TRACE )
{
   PHB_NDARRAY pA = hb_nd_paramMatrix( 1 );

   if( pA )
   {
      HB_SIZE i, n = HB_MIN( pA->shape[ 0 ], pA->shape[ 1 ] );
      double d = 0;

      for( i = 0; i < n; ++i )
         d += pA->pData[ i * pA->shape[ 1 ] + i ];
      hb_retnd( d );
   }
   else
      hb_nd_errArg();
}

/* nd_Diag( <pVector> ) -> <pDiagonalMatrix>
 * nd_Diag( <pMatrix> ) -> <pDiagonalVector> */
HB_FUNC( ND_DIAG )
{
   PHB_NDARRAY pA = hb_nd_param( 1 );

   if( pA && pA->iDim == 1 )
   {
      HB_SIZE n = pA->shape[ 0 ], i;
      PHB_ITEM pItem;
      PHB_NDARRAY pR = hb_nd_new2( n, n, HB_TRUE, &pItem );

      for( i = 0; i < n; ++i )
         pR->pData[ i * n + i ] = pA->pData[ i ];
      hb_itemReturnRelease( pItem );
   }
   else if( pA && pA->iDim == 2 )
   {
      HB_SIZE i, n = HB_MIN( pA->shape[ 0 ], pA->shape[ 1 ] );
      PHB_ITEM pItem;
      PHB_NDARRAY pR = hb_nd_new1( n, HB_FALSE, &pItem );

      for( i = 0; i < n; ++i )
         pR->pData[ i ] = pA->pData[ i * pA->shape[ 1 ] + i ];
      hb_itemReturnRelease( pItem );
   }
   else
      hb_nd_errArg();
}

static void hb_nd_tri( HB_BOOL fUpper )
{
   PHB_NDARRAY pA = hb_nd_paramMatrix( 1 );

   if( pA && ( HB_ISNIL( 2 ) || HB_ISNUM( 2 ) ) )
   {
      HB_ISIZ k = hb_parns( 2 ), i, j;
      HB_ISIZ m = ( HB_ISIZ ) pA->shape[ 0 ], n = ( HB_ISIZ ) pA->shape[ 1 ];
      PHB_ITEM pItem;
      PHB_NDARRAY pR = hb_nd_new( 2, pA->shape, HB_FALSE, &pItem );

      for( i = 0; i < m; ++i )
         for( j = 0; j < n; ++j )
            pR->pData[ i * n + j ] = ( fUpper ? j - i >= k : j - i <= k ) ?
                                     pA->pData[ i * n + j ] : 0;
      hb_itemReturnRelease( pItem );
   }
   else
      hb_nd_errArg();
}

/* nd_Triu( <pMatrix> [, <nK>=0] ) -> upper triangle (zero below k-th diagonal) */
HB_FUNC( ND_TRIU ) { hb_nd_tri( HB_TRUE ); }
/* nd_Tril( <pMatrix> [, <nK>=0] ) -> lower triangle (zero above k-th diagonal) */
HB_FUNC( ND_TRIL ) { hb_nd_tri( HB_FALSE ); }

/* ------------------------------------------------------------------ */
/* general (non-symmetric) eigenvalue problem                          */
/* ------------------------------------------------------------------ */

/* Hessenberg reduction (orthes) + Francis double shift QR with
 * eigenvectors (hqr2), after EISPACK / JAMA (public domain).
 * Eigenvalues: wr + i*wi; complex pairs are adjacent, positive
 * imaginary part first. Eigenvectors in v (n x n, columns): for a pair
 * j, j+1 column j holds real and j+1 imaginary part of vector j.
 * Returns HB_FALSE when QR iteration did not converge. */

#define HB_ND_H( i, j )  h[ ( HB_SIZE ) ( i ) * ( HB_SIZE ) nn + ( HB_SIZE ) ( j ) ]
#define HB_ND_V( i, j )  v[ ( HB_SIZE ) ( i ) * ( HB_SIZE ) nn + ( HB_SIZE ) ( j ) ]

static void hb_nd_cdiv( double xr, double xi, double yr, double yi, double * pr, double * pi )
{
   double r, d;

   if( fabs( yr ) > fabs( yi ) )
   {
      r = yi / yr;
      d = yr + r * yi;
      *pr = ( xr + r * xi ) / d;
      *pi = ( xi - r * xr ) / d;
   }
   else
   {
      r = yr / yi;
      d = yi + r * yr;
      *pr = ( r * xr + xi ) / d;
      *pi = ( r * xi - xr ) / d;
   }
}

static void hb_nd_orthes( double * h, double * v, HB_ISIZ nn )
{
   HB_ISIZ low = 0, high = nn - 1, m, i, j;
   double * ort = ( double * ) hb_xgrabz( ( HB_SIZE ) ( nn ? nn : 1 ) * sizeof( double ) );

   for( m = low + 1; m <= high - 1; ++m )
   {
      double scale = 0;

      for( i = m; i <= high; ++i )
         scale += fabs( HB_ND_H( i, m - 1 ) );
      if( scale != 0 )
      {
         double hh = 0, g;

         for( i = high; i >= m; --i )
         {
            ort[ i ] = HB_ND_H( i, m - 1 ) / scale;
            hh += ort[ i ] * ort[ i ];
         }
         g = sqrt( hh );
         if( ort[ m ] > 0 )
            g = -g;
         hh -= ort[ m ] * g;
         ort[ m ] -= g;
         for( j = m; j < nn; ++j )
         {
            double f = 0;
            for( i = high; i >= m; --i )
               f += ort[ i ] * HB_ND_H( i, j );
            f /= hh;
            for( i = m; i <= high; ++i )
               HB_ND_H( i, j ) -= f * ort[ i ];
         }
         for( i = 0; i <= high; ++i )
         {
            double f = 0;
            for( j = high; j >= m; --j )
               f += ort[ j ] * HB_ND_H( i, j );
            f /= hh;
            for( j = m; j <= high; ++j )
               HB_ND_H( i, j ) -= f * ort[ j ];
         }
         ort[ m ] = scale * ort[ m ];
         HB_ND_H( m, m - 1 ) = scale * g;
      }
   }

   for( i = 0; i < nn; ++i )
      for( j = 0; j < nn; ++j )
         HB_ND_V( i, j ) = i == j ? 1 : 0;

   for( m = high - 1; m >= low + 1; --m )
   {
      if( HB_ND_H( m, m - 1 ) != 0 )
      {
         for( i = m + 1; i <= high; ++i )
            ort[ i ] = HB_ND_H( i, m - 1 );
         for( j = m; j <= high; ++j )
         {
            double g = 0;
            for( i = m; i <= high; ++i )
               g += ort[ i ] * HB_ND_V( i, j );
            g = ( g / ort[ m ] ) / HB_ND_H( m, m - 1 );
            for( i = m; i <= high; ++i )
               HB_ND_V( i, j ) += g * ort[ i ];
         }
      }
   }
   hb_xfree( ort );
}

static HB_BOOL hb_nd_hqr2( double * h, double * v, double * d, double * e, HB_ISIZ nn,
                           HB_BOOL fVectors )
{
   HB_ISIZ n = nn - 1, low = 0, high = nn - 1, i, j, k, l, m;
   double eps = DBL_EPSILON, exshift = 0;
   double p = 0, q = 0, r = 0, s = 0, z = 0, t, w, x, y, norm = 0;
   long iter = 0, iTotal = 0, iMax = 100 * ( long ) ( nn > 0 ? nn : 1 );

   for( i = 0; i < nn; ++i )
      for( j = ( i > 0 ? i - 1 : 0 ); j < nn; ++j )
         norm += fabs( HB_ND_H( i, j ) );

   while( n >= low )
   {
      l = n;
      while( l > low )
      {
         s = fabs( HB_ND_H( l - 1, l - 1 ) ) + fabs( HB_ND_H( l, l ) );
         if( s == 0 )
            s = norm;
         if( fabs( HB_ND_H( l, l - 1 ) ) < eps * s )
            break;
         --l;
      }

      if( l == n )                /* one root found */
      {
         HB_ND_H( n, n ) += exshift;
         d[ n ] = HB_ND_H( n, n );
         e[ n ] = 0;
         --n;
         iter = 0;
      }
      else if( l == n - 1 )       /* two roots found */
      {
         w = HB_ND_H( n, n - 1 ) * HB_ND_H( n - 1, n );
         p = ( HB_ND_H( n - 1, n - 1 ) - HB_ND_H( n, n ) ) / 2.0;
         q = p * p + w;
         z = sqrt( fabs( q ) );
         HB_ND_H( n, n ) += exshift;
         HB_ND_H( n - 1, n - 1 ) += exshift;
         x = HB_ND_H( n, n );

         if( q >= 0 )             /* real pair */
         {
            z = p >= 0 ? p + z : p - z;
            d[ n - 1 ] = x + z;
            d[ n ] = d[ n - 1 ];
            if( z != 0 )
               d[ n ] = x - w / z;
            e[ n - 1 ] = 0;
            e[ n ] = 0;
            x = HB_ND_H( n, n - 1 );
            s = fabs( x ) + fabs( z );
            p = x / s;
            q = z / s;
            r = sqrt( p * p + q * q );
            p /= r;
            q /= r;
            for( j = n - 1; j < nn; ++j )
            {
               z = HB_ND_H( n - 1, j );
               HB_ND_H( n - 1, j ) = q * z + p * HB_ND_H( n, j );
               HB_ND_H( n, j ) = q * HB_ND_H( n, j ) - p * z;
            }
            for( i = 0; i <= n; ++i )
            {
               z = HB_ND_H( i, n - 1 );
               HB_ND_H( i, n - 1 ) = q * z + p * HB_ND_H( i, n );
               HB_ND_H( i, n ) = q * HB_ND_H( i, n ) - p * z;
            }
            for( i = low; i <= high; ++i )
            {
               z = HB_ND_V( i, n - 1 );
               HB_ND_V( i, n - 1 ) = q * z + p * HB_ND_V( i, n );
               HB_ND_V( i, n ) = q * HB_ND_V( i, n ) - p * z;
            }
         }
         else                     /* complex pair */
         {
            d[ n - 1 ] = x + p;
            d[ n ] = x + p;
            e[ n - 1 ] = z;
            e[ n ] = -z;
         }
         n -= 2;
         iter = 0;
      }
      else                        /* no convergence yet */
      {
         x = HB_ND_H( n, n );
         y = 0;
         w = 0;
         if( l < n )
         {
            y = HB_ND_H( n - 1, n - 1 );
            w = HB_ND_H( n, n - 1 ) * HB_ND_H( n - 1, n );
         }
         if( iter == 10 )         /* Wilkinson's ad hoc shift */
         {
            exshift += x;
            for( i = low; i <= n; ++i )
               HB_ND_H( i, i ) -= x;
            s = fabs( HB_ND_H( n, n - 1 ) ) + fabs( HB_ND_H( n - 1, n - 2 ) );
            x = y = 0.75 * s;
            w = -0.4375 * s * s;
         }
         if( iter == 30 )         /* MATLAB's ad hoc shift */
         {
            s = ( y - x ) / 2.0;
            s = s * s + w;
            if( s > 0 )
            {
               s = sqrt( s );
               if( y < x )
                  s = -s;
               s = x - w / ( ( y - x ) / 2.0 + s );
               for( i = low; i <= n; ++i )
                  HB_ND_H( i, i ) -= s;
               exshift += s;
               x = y = w = 0.964;
            }
         }
         ++iter;
         if( ++iTotal > iMax )
            return HB_FALSE;

         /* look for two consecutive small sub-diagonal elements */
         m = n - 2;
         while( m >= l )
         {
            z = HB_ND_H( m, m );
            r = x - z;
            s = y - z;
            p = ( r * s - w ) / HB_ND_H( m + 1, m ) + HB_ND_H( m, m + 1 );
            q = HB_ND_H( m + 1, m + 1 ) - z - r - s;
            r = HB_ND_H( m + 2, m + 1 );
            s = fabs( p ) + fabs( q ) + fabs( r );
            p /= s;
            q /= s;
            r /= s;
            if( m == l )
               break;
            if( fabs( HB_ND_H( m, m - 1 ) ) * ( fabs( q ) + fabs( r ) ) <
                eps * ( fabs( p ) * ( fabs( HB_ND_H( m - 1, m - 1 ) ) + fabs( z ) +
                                      fabs( HB_ND_H( m + 1, m + 1 ) ) ) ) )
               break;
            --m;
         }
         for( i = m + 2; i <= n; ++i )
         {
            HB_ND_H( i, i - 2 ) = 0;
            if( i > m + 2 )
               HB_ND_H( i, i - 3 ) = 0;
         }

         /* double QR step involving rows l:n and columns m:n */
         for( k = m; k <= n - 1; ++k )
         {
            HB_BOOL notlast = k != n - 1;

            if( k != m )
            {
               p = HB_ND_H( k, k - 1 );
               q = HB_ND_H( k + 1, k - 1 );
               r = notlast ? HB_ND_H( k + 2, k - 1 ) : 0;
               x = fabs( p ) + fabs( q ) + fabs( r );
               if( x == 0 )
                  continue;
               p /= x;
               q /= x;
               r /= x;
            }
            s = sqrt( p * p + q * q + r * r );
            if( p < 0 )
               s = -s;
            if( s != 0 )
            {
               if( k != m )
                  HB_ND_H( k, k - 1 ) = -s * x;
               else if( l != m )
                  HB_ND_H( k, k - 1 ) = -HB_ND_H( k, k - 1 );
               p += s;
               x = p / s;
               y = q / s;
               z = r / s;
               q /= p;
               r /= p;
               for( j = k; j < nn; ++j )
               {
                  p = HB_ND_H( k, j ) + q * HB_ND_H( k + 1, j );
                  if( notlast )
                  {
                     p += r * HB_ND_H( k + 2, j );
                     HB_ND_H( k + 2, j ) -= p * z;
                  }
                  HB_ND_H( k, j ) -= p * x;
                  HB_ND_H( k + 1, j ) -= p * y;
               }
               for( i = 0; i <= HB_MIN( n, k + 3 ); ++i )
               {
                  p = x * HB_ND_H( i, k ) + y * HB_ND_H( i, k + 1 );
                  if( notlast )
                  {
                     p += z * HB_ND_H( i, k + 2 );
                     HB_ND_H( i, k + 2 ) -= p * r;
                  }
                  HB_ND_H( i, k ) -= p;
                  HB_ND_H( i, k + 1 ) -= p * q;
               }
               for( i = low; i <= high; ++i )
               {
                  p = x * HB_ND_V( i, k ) + y * HB_ND_V( i, k + 1 );
                  if( notlast )
                  {
                     p += z * HB_ND_V( i, k + 2 );
                     HB_ND_V( i, k + 2 ) -= p * r;
                  }
                  HB_ND_V( i, k ) -= p;
                  HB_ND_V( i, k + 1 ) -= p * q;
               }
            }
         }
      }
   }

   if( ! fVectors || norm == 0 )
      return HB_TRUE;

   /* back substitution: eigenvectors of the upper triangular form */
   for( n = nn - 1; n >= 0; --n )
   {
      p = d[ n ];
      q = e[ n ];

      if( q == 0 )                /* real vector */
      {
         l = n;
         HB_ND_H( n, n ) = 1;
         for( i = n - 1; i >= 0; --i )
         {
            w = HB_ND_H( i, i ) - p;
            r = 0;
            for( j = l; j <= n; ++j )
               r += HB_ND_H( i, j ) * HB_ND_H( j, n );
            if( e[ i ] < 0 )
            {
               z = w;
               s = r;
            }
            else
            {
               l = i;
               if( e[ i ] == 0 )
                  HB_ND_H( i, n ) = w != 0 ? -r / w : -r / ( eps * norm );
               else
               {
                  x = HB_ND_H( i, i + 1 );
                  y = HB_ND_H( i + 1, i );
                  q = ( d[ i ] - p ) * ( d[ i ] - p ) + e[ i ] * e[ i ];
                  t = ( x * s - z * r ) / q;
                  HB_ND_H( i, n ) = t;
                  if( fabs( x ) > fabs( z ) )
                     HB_ND_H( i + 1, n ) = ( -r - w * t ) / x;
                  else
                     HB_ND_H( i + 1, n ) = ( -s - y * t ) / z;
               }
               t = fabs( HB_ND_H( i, n ) );
               if( ( eps * t ) * t > 1 )
                  for( j = i; j <= n; ++j )
                     HB_ND_H( j, n ) /= t;
            }
         }
      }
      else if( q < 0 )            /* complex vector */
      {
         l = n - 1;
         if( fabs( HB_ND_H( n, n - 1 ) ) > fabs( HB_ND_H( n - 1, n ) ) )
         {
            HB_ND_H( n - 1, n - 1 ) = q / HB_ND_H( n, n - 1 );
            HB_ND_H( n - 1, n ) = -( HB_ND_H( n, n ) - p ) / HB_ND_H( n, n - 1 );
         }
         else
            hb_nd_cdiv( 0, -HB_ND_H( n - 1, n ), HB_ND_H( n - 1, n - 1 ) - p, q,
                        &HB_ND_H( n - 1, n - 1 ), &HB_ND_H( n - 1, n ) );
         HB_ND_H( n, n - 1 ) = 0;
         HB_ND_H( n, n ) = 1;
         for( i = n - 2; i >= 0; --i )
         {
            double ra = 0, sa = 0, vr, vi;

            for( j = l; j <= n; ++j )
            {
               ra += HB_ND_H( i, j ) * HB_ND_H( j, n - 1 );
               sa += HB_ND_H( i, j ) * HB_ND_H( j, n );
            }
            w = HB_ND_H( i, i ) - p;
            if( e[ i ] < 0 )
            {
               z = w;
               r = ra;
               s = sa;
            }
            else
            {
               l = i;
               if( e[ i ] == 0 )
                  hb_nd_cdiv( -ra, -sa, w, q, &HB_ND_H( i, n - 1 ), &HB_ND_H( i, n ) );
               else
               {
                  x = HB_ND_H( i, i + 1 );
                  y = HB_ND_H( i + 1, i );
                  vr = ( d[ i ] - p ) * ( d[ i ] - p ) + e[ i ] * e[ i ] - q * q;
                  vi = ( d[ i ] - p ) * 2.0 * q;
                  if( vr == 0 && vi == 0 )
                     vr = eps * norm * ( fabs( w ) + fabs( q ) + fabs( x ) + fabs( y ) + fabs( z ) );
                  hb_nd_cdiv( x * r - z * ra + q * sa, x * s - z * sa - q * ra, vr, vi,
                              &HB_ND_H( i, n - 1 ), &HB_ND_H( i, n ) );
                  if( fabs( x ) > fabs( z ) + fabs( q ) )
                  {
                     HB_ND_H( i + 1, n - 1 ) = ( -ra - w * HB_ND_H( i, n - 1 ) + q * HB_ND_H( i, n ) ) / x;
                     HB_ND_H( i + 1, n ) = ( -sa - w * HB_ND_H( i, n ) - q * HB_ND_H( i, n - 1 ) ) / x;
                  }
                  else
                     hb_nd_cdiv( -r - y * HB_ND_H( i, n - 1 ), -s - y * HB_ND_H( i, n ), z, q,
                                 &HB_ND_H( i + 1, n - 1 ), &HB_ND_H( i + 1, n ) );
               }
               t = HB_MAX( fabs( HB_ND_H( i, n - 1 ) ), fabs( HB_ND_H( i, n ) ) );
               if( ( eps * t ) * t > 1 )
                  for( j = i; j <= n; ++j )
                  {
                     HB_ND_H( j, n - 1 ) /= t;
                     HB_ND_H( j, n ) /= t;
                  }
            }
         }
      }
   }

   /* back transformation to eigenvectors of the original matrix */
   for( j = nn - 1; j >= low; --j )
      for( i = low; i <= high; ++i )
      {
         z = 0;
         for( k = low; k <= HB_MIN( j, high ); ++k )
            z += HB_ND_V( i, k ) * HB_ND_H( k, j );
         HB_ND_V( i, j ) = z;
      }
   return HB_TRUE;
}

#undef HB_ND_H
#undef HB_ND_V

/* eigen decomposition of n x n matrix a (not changed); wr/wi out,
 * optional complex eigenvectors vr/vi (n x n, unit length columns) */
static HB_BOOL hb_nd_eigGeneral( const double * a, HB_SIZE n, double * wr, double * wi,
                                 double * vr, double * vi )
{
   double * h = hb_nd_dup( a, n * n );
   double * v = ( double * ) hb_xgrab( ( n ? n * n : 1 ) * sizeof( double ) );
   HB_BOOL fOk;
   HB_SIZE i, j;

   hb_nd_orthes( h, v, ( HB_ISIZ ) n );
   fOk = hb_nd_hqr2( h, v, wr, wi, ( HB_ISIZ ) n, vr != NULL );

   if( fOk && vr )
   {
      for( j = 0; j < n; ++j )
      {
         double dNorm = 0;

         if( wi[ j ] > 0 && j + 1 < n )    /* pair: v[:,j] +/- i v[:,j+1] */
         {
            for( i = 0; i < n; ++i )
            {
               vr[ i * n + j ] = vr[ i * n + j + 1 ] = v[ i * n + j ];
               vi[ i * n + j ] = v[ i * n + j + 1 ];
               vi[ i * n + j + 1 ] = -v[ i * n + j + 1 ];
               dNorm += v[ i * n + j ] * v[ i * n + j ] + v[ i * n + j + 1 ] * v[ i * n + j + 1 ];
            }
            dNorm = sqrt( dNorm );
            if( dNorm > 0 )
               for( i = 0; i < n; ++i )
               {
                  vr[ i * n + j ] /= dNorm;
                  vr[ i * n + j + 1 ] /= dNorm;
                  vi[ i * n + j ] /= dNorm;
                  vi[ i * n + j + 1 ] /= dNorm;
               }
            ++j;
         }
         else
         {
            for( i = 0; i < n; ++i )
            {
               vr[ i * n + j ] = v[ i * n + j ];
               vi[ i * n + j ] = 0;
               dNorm += v[ i * n + j ] * v[ i * n + j ];
            }
            dNorm = sqrt( dNorm );
            if( dNorm > 0 )
               for( i = 0; i < n; ++i )
                  vr[ i * n + j ] /= dNorm;
         }
      }
   }
   hb_xfree( v );
   hb_xfree( h );
   return fOk;
}

static HB_BOOL hb_nd_allFinite( const HB_NDARRAY * p )
{
   HB_SIZE i;

   for( i = 0; i < p->nSize; ++i )
      if( !( p->pData[ i ] - p->pData[ i ] == 0 ) )
         return HB_FALSE;
   return HB_TRUE;
}

static void hb_nd_eigFunc( HB_BOOL fVectors )
{
   PHB_NDARRAY pA = hb_nd_paramSquare( 1 );

   if( pA && hb_nd_allFinite( pA ) )
   {
      HB_SIZE n = pA->shape[ 0 ];
      PHB_ITEM pWr, pWi, pVr = NULL, pVi = NULL;
      PHB_NDARRAY aWr = hb_nd_new1( n, HB_FALSE, &pWr );
      PHB_NDARRAY aWi = hb_nd_new1( n, HB_FALSE, &pWi );
      PHB_NDARRAY aVr = fVectors ? hb_nd_new2( n, n, HB_FALSE, &pVr ) : NULL;
      PHB_NDARRAY aVi = fVectors ? hb_nd_new2( n, n, HB_FALSE, &pVi ) : NULL;

      if( hb_nd_eigGeneral( pA->pData, n, aWr->pData, aWi->pData,
                            aVr ? aVr->pData : NULL, aVi ? aVi->pData : NULL ) )
      {
         PHB_ITEM pRet = hb_itemArrayNew( fVectors ? 4 : 2 );

         hb_arraySetForward( pRet, 1, pWr );
         hb_arraySetForward( pRet, 2, pWi );
         if( fVectors )
         {
            hb_arraySetForward( pRet, 3, pVr );
            hb_arraySetForward( pRet, 4, pVi );
         }
         hb_itemReturnRelease( pRet );
      }
      else
         hb_nd_errLinAlg( "eigenvalues did not converge" );
      hb_itemRelease( pWr );
      hb_itemRelease( pWi );
      if( pVr )
      {
         hb_itemRelease( pVr );
         hb_itemRelease( pVi );
      }
   }
   else
      hb_nd_errArg();
}

/* nd_Eig( <pSquare> ) -> { <pWRe>, <pWIm>, <pVRe>, <pVIm> }
 * eigenvalues w = WRe + i*WIm and eigenvectors (columns, unit length)
 * of any real square matrix: A @ V = V * w */
HB_FUNC( ND_EIG )     { hb_nd_eigFunc( HB_TRUE ); }
/* nd_EigVals( <pSquare> ) -> { <pWRe>, <pWIm> } */
HB_FUNC( ND_EIGVALS ) { hb_nd_eigFunc( HB_FALSE ); }

/* ------------------------------------------------------------------ */
/* polynomials (coefficients from highest power, like NumPy poly1d)    */
/* ------------------------------------------------------------------ */

/* 1D coefficient parameter: ND array or Harbour array of numbers */
static double * hb_nd_parCoef( int iParam, HB_SIZE * pn )
{
   PHB_NDARRAY p = hb_nd_param( iParam );
   PHB_ITEM pA = hb_param( iParam, HB_IT_ARRAY );
   double * c;
   HB_SIZE i, n;

   if( p && p->iDim == 1 )
      n = p->nSize;
   else if( ! p && pA )
   {
      n = hb_arrayLen( pA );
      for( i = 1; i <= n; ++i )
         if( ! ( hb_arrayGetType( pA, i ) & HB_IT_NUMERIC ) )
            return NULL;
   }
   else
      return NULL;
   c = ( double * ) hb_xgrab( ( n ? n : 1 ) * sizeof( double ) );
   for( i = 0; i < n; ++i )
      c[ i ] = p ? p->pData[ i ] : hb_arrayGetND( pA, i + 1 );
   *pn = n;
   return c;
}

static void hb_nd_retCoef( const double * c, HB_SIZE n )
{
   PHB_ITEM pItem;
   PHB_NDARRAY pRes = hb_nd_new1( n, HB_FALSE, &pItem );

   if( n )
      memcpy( pRes->pData, c, n * sizeof( double ) );
   hb_itemReturnRelease( pItem );
}

static PHB_ITEM hb_nd_pair2( PHB_ITEM p1, PHB_ITEM p2 )
{
   PHB_ITEM pRet = hb_itemArrayNew( 2 );

   hb_arraySetForward( pRet, 1, p1 );
   hb_arraySetForward( pRet, 2, p2 );
   hb_itemRelease( p1 );
   hb_itemRelease( p2 );
   return pRet;
}

/* nd_PolyVal( <pCoef>|<aCoef>, <nX>|<pX> ) -> <nY>|<pY>  (Horner) */
HB_FUNC( ND_POLYVAL )
{
   HB_SIZE n = 0, i, k;
   double * c = hb_nd_parCoef( 1, &n );
   PHB_NDARRAY pX = hb_nd_param( 2 );

   if( c && ( pX || HB_ISNUM( 2 ) ) )
   {
      if( pX )
      {
         PHB_ITEM pItem;
         PHB_NDARRAY pRes = hb_nd_new( pX->iDim, pX->shape, HB_FALSE, &pItem );

         for( k = 0; k < pX->nSize; ++k )
         {
            double x = pX->pData[ k ], y = 0;
            for( i = 0; i < n; ++i )
               y = y * x + c[ i ];
            pRes->pData[ k ] = y;
         }
         hb_itemReturnRelease( pItem );
      }
      else
      {
         double x = hb_parnd( 2 ), y = 0;
         for( i = 0; i < n; ++i )
            y = y * x + c[ i ];
         hb_retnd( y );
      }
   }
   else
      hb_nd_errArg();
   if( c )
      hb_xfree( c );
}

/* nd_PolyFit( <pX>, <pY>, <nDeg> ) -> <pCoef>  least squares polynomial fit */
HB_FUNC( ND_POLYFIT )
{
   PHB_NDARRAY pX = hb_nd_param( 1 );
   PHB_NDARRAY pY = hb_nd_param( 2 );

   if( pX && pY && pX->iDim == 1 && pY->iDim == 1 && pX->nSize == pY->nSize &&
       HB_ISNUM( 3 ) && hb_parns( 3 ) >= 0 && ( HB_SIZE ) hb_parns( 3 ) < pX->nSize )
   {
      HB_SIZE m = pX->nSize, nC = ( HB_SIZE ) hb_parns( 3 ) + 1, i, j;
      HB_NDARRAY vand;
      double * scale = ( double * ) hb_xgrab( nC * sizeof( double ) );
      double * coef = ( double * ) hb_xgrabz( nC * sizeof( double ) );
      PHB_ITEM pPinv;
      PHB_NDARRAY aP;

      /* Vandermonde matrix, columns x^deg .. x^0, scaled to unit norm */
      memset( &vand, 0, sizeof( vand ) );
      vand.iDim = 2;
      vand.shape[ 0 ] = m;
      vand.shape[ 1 ] = nC;
      vand.nSize = m * nC;
      vand.pData = ( double * ) hb_xgrab( m * nC * sizeof( double ) );
      for( i = 0; i < m; ++i )
      {
         double xp = 1;
         for( j = nC; j-- > 0; )
         {
            vand.pData[ i * nC + j ] = xp;
            xp *= pX->pData[ i ];
         }
      }
      for( j = 0; j < nC; ++j )
      {
         double s = 0;
         for( i = 0; i < m; ++i )
            s += vand.pData[ i * nC + j ] * vand.pData[ i * nC + j ];
         scale[ j ] = s > 0 ? sqrt( s ) : 1;
         for( i = 0; i < m; ++i )
            vand.pData[ i * nC + j ] /= scale[ j ];
      }
      pPinv = hb_nd_pinvItem( &vand, DBL_EPSILON * ( double ) m );
      aP = hb_nd_itemArr( pPinv );
      for( j = 0; j < nC; ++j )
      {
         double s = 0;
         for( i = 0; i < m; ++i )
            s += aP->pData[ j * m + i ] * pY->pData[ i ];
         coef[ j ] = s / scale[ j ];
      }
      hb_itemRelease( pPinv );
      hb_nd_retCoef( coef, nC );
      hb_xfree( vand.pData );
      hb_xfree( coef );
      hb_xfree( scale );
   }
   else
      hb_nd_errArg();
}

/* nd_Roots( <pCoef>|<aCoef> ) -> { <pRe>, <pIm> }  roots of polynomial
 * (eigenvalues of companion matrix, like NumPy) */
HB_FUNC( ND_ROOTS )
{
   HB_SIZE n = 0, i, nFirst = 0, nLast, nZero, nDeg;
   double * c = hb_nd_parCoef( 1, &n );

   if( c )
   {
      PHB_ITEM pRe, pIm;
      PHB_NDARRAY aRe, aIm;

      while( nFirst < n && c[ nFirst ] == 0 )   /* leading zeros */
         ++nFirst;
      nLast = n;
      while( nLast > nFirst && c[ nLast - 1 ] == 0 )   /* trailing zeros = roots 0 */
         --nLast;
      nZero = n - nLast;
      nDeg = nLast > nFirst ? nLast - nFirst - 1 : 0;

      aRe = hb_nd_new1( nDeg + ( nLast > nFirst ? nZero : 0 ), HB_TRUE, &pRe );
      aIm = hb_nd_new1( aRe->nSize, HB_TRUE, &pIm );
      if( nDeg > 0 )
      {
         double * comp = ( double * ) hb_xgrabz( nDeg * nDeg * sizeof( double ) );

         for( i = 0; i < nDeg; ++i )
            comp[ i ] = -c[ nFirst + 1 + i ] / c[ nFirst ];
         for( i = 1; i < nDeg; ++i )
            comp[ i * nDeg + i - 1 ] = 1;
         if( ! hb_nd_eigGeneral( comp, nDeg, aRe->pData, aIm->pData, NULL, NULL ) )
         {
            hb_xfree( comp );
            hb_xfree( c );
            hb_itemRelease( pRe );
            hb_itemRelease( pIm );
            hb_nd_errLinAlg( "root finding did not converge" );
            return;
         }
         hb_xfree( comp );
      }
      hb_itemReturnRelease( hb_nd_pair2( pRe, pIm ) );
      hb_xfree( c );
   }
   else
      hb_nd_errArg();
}

/* nd_PolyDer( <pCoef> [, <nOrder>=1] ) -> <pCoef> */
HB_FUNC( ND_POLYDER )
{
   HB_SIZE n = 0, i, t;
   double * c = hb_nd_parCoef( 1, &n );

   if( c && ( HB_ISNIL( 2 ) || ( HB_ISNUM( 2 ) && hb_parns( 2 ) >= 0 ) ) )
   {
      HB_SIZE nOrd = HB_ISNUM( 2 ) ? ( HB_SIZE ) hb_parns( 2 ) : 1;

      for( t = 0; t < nOrd && n > 0; ++t )
      {
         for( i = 0; i + 1 < n; ++i )
            c[ i ] *= ( double ) ( n - 1 - i );
         --n;
      }
      if( n == 0 )
      {
         c[ 0 ] = 0;
         n = 1;
      }
      hb_nd_retCoef( c, n );
   }
   else
      hb_nd_errArg();
   if( c )
      hb_xfree( c );
}

/* nd_PolyInt( <pCoef> [, <nOrder>=1] [, <nK>=0] ) -> <pCoef>
 * integral, constant of integration nK */
HB_FUNC( ND_POLYINT )
{
   HB_SIZE n = 0, i, t;
   double * c = hb_nd_parCoef( 1, &n );

   if( c && ( HB_ISNIL( 2 ) || ( HB_ISNUM( 2 ) && hb_parns( 2 ) >= 0 ) ) &&
       ( HB_ISNIL( 3 ) || HB_ISNUM( 3 ) ) )
   {
      HB_SIZE nOrd = HB_ISNUM( 2 ) ? ( HB_SIZE ) hb_parns( 2 ) : 1;
      double k = hb_parnd( 3 );

      c = ( double * ) hb_xrealloc( c, ( n + nOrd + 1 ) * sizeof( double ) );
      for( t = 0; t < nOrd; ++t )
      {
         for( i = 0; i < n; ++i )
            c[ i ] /= ( double ) ( n - i );
         c[ n++ ] = k;
      }
      hb_nd_retCoef( c, n );
   }
   else
      hb_nd_errArg();
   if( c )
      hb_xfree( c );
}

static void hb_nd_polyAddSub( HB_BOOL fSub )
{
   HB_SIZE n1 = 0, n2 = 0, i;
   double * a = hb_nd_parCoef( 1, &n1 );
   double * b = hb_nd_parCoef( 2, &n2 );

   if( a && b )
   {
      HB_SIZE n = HB_MAX( n1, n2 );
      double * r = ( double * ) hb_xgrabz( ( n ? n : 1 ) * sizeof( double ) );

      for( i = 0; i < n1; ++i )
         r[ n - n1 + i ] += a[ i ];
      for( i = 0; i < n2; ++i )
         r[ n - n2 + i ] += fSub ? -b[ i ] : b[ i ];
      hb_nd_retCoef( r, n );
      hb_xfree( r );
   }
   else
      hb_nd_errArg();
   if( a )
      hb_xfree( a );
   if( b )
      hb_xfree( b );
}

/* nd_PolyAdd( <p1>, <p2> ) / nd_PolySub() -> <pCoef> */
HB_FUNC( ND_POLYADD ) { hb_nd_polyAddSub( HB_FALSE ); }
HB_FUNC( ND_POLYSUB ) { hb_nd_polyAddSub( HB_TRUE ); }

/* nd_PolyMul( <p1>, <p2> ) -> <pCoef> */
HB_FUNC( ND_POLYMUL )
{
   HB_SIZE n1 = 0, n2 = 0, i, j;
   double * a = hb_nd_parCoef( 1, &n1 );
   double * b = hb_nd_parCoef( 2, &n2 );

   if( a && b && n1 && n2 )
   {
      double * r = ( double * ) hb_xgrabz( ( n1 + n2 - 1 ) * sizeof( double ) );

      for( i = 0; i < n1; ++i )
         for( j = 0; j < n2; ++j )
            r[ i + j ] += a[ i ] * b[ j ];
      hb_nd_retCoef( r, n1 + n2 - 1 );
      hb_xfree( r );
   }
   else
      hb_nd_errArg();
   if( a )
      hb_xfree( a );
   if( b )
      hb_xfree( b );
}

/* nd_PolyDiv( <pNum>, <pDen> ) -> { <pQuotient>, <pRemainder> } */
HB_FUNC( ND_POLYDIV )
{
   HB_SIZE n1 = 0, n2 = 0, i, j, nF = 0;
   double * a = hb_nd_parCoef( 1, &n1 );
   double * b = hb_nd_parCoef( 2, &n2 );

   while( b && nF < n2 && b[ nF ] == 0 )
      ++nF;

   if( a && b && nF < n2 && n1 )
   {
      HB_SIZE nd = n2 - nF;
      PHB_ITEM pQ, pR;
      PHB_NDARRAY aQ, aR;

      if( n1 < nd )   /* degree of numerator lower: q = 0, r = numerator */
      {
         aQ = hb_nd_new1( 1, HB_TRUE, &pQ );
         aR = hb_nd_new1( n1, HB_FALSE, &pR );
         memcpy( aR->pData, a, n1 * sizeof( double ) );
      }
      else
      {
         HB_SIZE nq = n1 - nd + 1, nR = nd > 1 ? nd - 1 : 1;
         double * r = hb_nd_dup( a, n1 );

         aQ = hb_nd_new1( nq, HB_FALSE, &pQ );
         for( i = 0; i < nq; ++i )
         {
            double f = r[ i ] / b[ nF ];

            aQ->pData[ i ] = f;
            for( j = 0; j < nd; ++j )
               r[ i + j ] -= f * b[ nF + j ];
         }
         aR = hb_nd_new1( nR, HB_TRUE, &pR );
         if( nd > 1 )
            memcpy( aR->pData, r + n1 - nR, nR * sizeof( double ) );
         hb_xfree( r );
      }
      hb_itemReturnRelease( hb_nd_pair2( pQ, pR ) );
   }
   else
      hb_nd_errArg();
   if( a )
      hb_xfree( a );
   if( b )
      hb_xfree( b );
}
