/*
 * hbnumpy - text (CSV) input / output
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
 * Reading:
 *    nd_FromText( <cText>  [, <cDelim>=","] [, <nSkipRows>=0] [, <aUseCols>]
 *                 [, <cDecimal>="."] [, @<aHeader>] ) -> <pND2D>
 *    nd_LoadTxt(  <cFile>  [, ...same...] ) -> <pND2D> | NIL when file
 *                 cannot be read
 *    - <cDelim> " " means any run of spaces/tabs
 *    - first <nSkipRows> lines are skipped; fields of the last skipped
 *      line are stored to <aHeader> (column names)
 *    - empty lines and lines starting with "#" are ignored
 *    - "quoted" fields are supported, UTF-8 BOM is skipped
 *    - empty or non-numeric fields become NaN (missing values) - use
 *      nd_NanMean() etc. or nd_NanToNum() on the result
 *    - <aUseCols>: 1-based column numbers (negative from end)
 *    - <cDecimal> "," for files with decimal comma (e.g. "1,5;2,25")
 *
 * Writing:
 *    nd_ToText( <pND> [, <cDelim>=","] [, <cDecimal>="."] [, <aHeader>] ) -> <cText>
 *    nd_SaveTxt( <cFile>, <pND> [, <cDelim>] [, <cDecimal>] [, <aHeader>] ) -> <lOk>
 *    - 1D array is written as one column, 2D as a table
 *    - numbers are written with the shortest text that reads back
 *      to exactly the same value; NaN -> "nan", infinity -> "inf"/"-inf"
 */

#include <math.h>
#include <string.h>
#include <stdlib.h>
#include <stdio.h>
#include <float.h>

#include "hbapi.h"
#include "hbapiitm.h"
#include "hbapierr.h"
#include "hbapifs.h"

#include "hbndarr.h"

/* ------------------------------------------------------------------ */
/* reading                                                             */
/* ------------------------------------------------------------------ */

typedef struct
{
   const char * p;
   HB_SIZE      n;
}
HB_ND_FIELD;

typedef struct
{
   HB_ND_FIELD * pFields;
   HB_SIZE       nCount;
   HB_SIZE       nAlloc;
}
HB_ND_FIELDS;

static void hb_nd_fieldAdd( HB_ND_FIELDS * f, const char * p, HB_SIZE n )
{
   if( f->nCount == f->nAlloc )
   {
      f->nAlloc = f->nAlloc ? f->nAlloc * 2 : 16;
      f->pFields = ( HB_ND_FIELD * ) hb_xrealloc( f->pFields, f->nAlloc * sizeof( HB_ND_FIELD ) );
   }
   f->pFields[ f->nCount ].p = p;
   f->pFields[ f->nCount++ ].n = n;
}

#define HB_ND_ISBLANK( c )  ( ( c ) == ' ' || ( c ) == '\t' )

/* split one line into raw fields (quotes kept); cDelim 0 = whitespace runs */
static void hb_nd_splitLine( const char * p, HB_SIZE n, char cDelim, HB_ND_FIELDS * f )
{
   HB_SIZE i = 0;

   f->nCount = 0;
   if( cDelim == 0 )
   {
      for( ;; )
      {
         HB_SIZE nStart;

         while( i < n && HB_ND_ISBLANK( p[ i ] ) )
            ++i;
         if( i >= n )
            break;
         nStart = i;
         if( p[ i ] == '"' )
         {
            for( ++i; i < n; ++i )
               if( p[ i ] == '"' )
               {
                  if( i + 1 < n && p[ i + 1 ] == '"' )
                     ++i;
                  else
                     break;
               }
            if( i < n )
               ++i;
         }
         while( i < n && ! HB_ND_ISBLANK( p[ i ] ) )
            ++i;
         hb_nd_fieldAdd( f, p + nStart, i - nStart );
      }
      return;
   }

   for( ;; )
   {
      HB_SIZE nStart = i;
      HB_BOOL fQuote = HB_FALSE;

      while( i < n && ( fQuote || p[ i ] != cDelim ) )
      {
         if( p[ i ] == '"' )
            fQuote = ! fQuote;    /* "" inside quotes toggles twice */
         ++i;
      }
      hb_nd_fieldAdd( f, p + nStart, i - nStart );
      if( i >= n )
         break;
      ++i;   /* skip delimiter */
   }
}

/* trim blanks and surrounding quotes */
static void hb_nd_fieldTrim( const char ** pp, HB_SIZE * pn, HB_BOOL * pfQuoted )
{
   const char * p = *pp;
   HB_SIZE n = *pn;

   while( n && HB_ND_ISBLANK( *p ) )
   {
      ++p;
      --n;
   }
   while( n && HB_ND_ISBLANK( p[ n - 1 ] ) )
      --n;
   *pfQuoted = HB_FALSE;
   if( n >= 2 && p[ 0 ] == '"' && p[ n - 1 ] == '"' )
   {
      ++p;
      n -= 2;
      *pfQuoted = HB_TRUE;
   }
   *pp = p;
   *pn = n;
}

/* The exact fast paths below need IEEE double arithmetic without excess
 * precision. x87 FPU (32-bit x86 without SSE2 math) computes in 80 bits and
 * rounds twice, which gives wrong last bit - there the FPU precision is set
 * to 53 bits while converting (Windows), or the fast paths are disabled. */
#if defined( FLT_EVAL_METHOD ) && FLT_EVAL_METHOD == 0
#  define HB_ND_FAST_NUM      1
#  define HB_ND_FPU_SAVE()
#  define HB_ND_FPU_RESTORE()
#elif defined( HB_OS_WIN ) && defined( _MCW_PC ) && defined( _PC_53 )
#  define HB_ND_FAST_NUM      1
#  define HB_ND_FPU_SAVE()    unsigned int uiFpuCW = _controlfp( 0, 0 ); _controlfp( _PC_53, _MCW_PC )
#  define HB_ND_FPU_RESTORE() _controlfp( uiFpuCW, _MCW_PC )
#else
#  define HB_ND_FAST_NUM      0
#  define HB_ND_FPU_SAVE()
#  define HB_ND_FPU_RESTORE()
#endif

/* exact powers of ten representable in double */
static const double s_dPow10[ 23 ] = {
   1e0, 1e1, 1e2, 1e3, 1e4, 1e5, 1e6, 1e7, 1e8, 1e9, 1e10, 1e11,
   1e12, 1e13, 1e14, 1e15, 1e16, 1e17, 1e18, 1e19, 1e20, 1e21, 1e22 };

#define HB_ND_2P53  9007199254740992.0

/* Clinger's fast path: decimal with mantissa <= 2^53 and |exp10| <= 22
 * is converted exactly by one multiplication/division (both operands
 * exact, IEEE rounding is correct). Returns HB_FALSE when not applicable */
static HB_BOOL hb_nd_fastStrtod( const char * s, double * pd )
{
   HB_U64 m = 0;
   int iDigits = 0, iExp = 0, iSign = 1;
   HB_BOOL fAny = HB_FALSE;
   double d;

   if( ! HB_ND_FAST_NUM )
      return HB_FALSE;
   if( *s == '+' || *s == '-' )
      iSign = *s++ == '-' ? -1 : 1;
   while( *s >= '0' && *s <= '9' )
   {
      if( m || *s != '0' )
      {
         if( ++iDigits > 15 )
            return HB_FALSE;
         m = m * 10 + ( HB_U64 ) ( *s - '0' );
      }
      fAny = HB_TRUE;
      ++s;
   }
   if( *s == '.' )
   {
      ++s;
      while( *s >= '0' && *s <= '9' )
      {
         if( m || *s != '0' )
         {
            if( ++iDigits > 15 )
               return HB_FALSE;
            m = m * 10 + ( HB_U64 ) ( *s - '0' );
         }
         --iExp;
         fAny = HB_TRUE;
         ++s;
      }
   }
   if( ! fAny )
      return HB_FALSE;
   if( *s == 'e' || *s == 'E' )
   {
      int iE = 0, iESign = 1;

      ++s;
      if( *s == '+' || *s == '-' )
         iESign = *s++ == '-' ? -1 : 1;
      if( !( *s >= '0' && *s <= '9' ) )
         return HB_FALSE;
      while( *s >= '0' && *s <= '9' )
      {
         if( iE < 10000 )
            iE = iE * 10 + ( *s - '0' );
         ++s;
      }
      iExp += iESign * iE;
   }
   if( *s != '\0' )
      return HB_FALSE;
   if( m == 0 )
      d = 0;
   else if( iExp >= 0 && iExp <= 22 )
      d = ( double ) m * s_dPow10[ iExp ];
   else if( iExp < 0 && iExp >= -22 )
      d = ( double ) m / s_dPow10[ -iExp ];
   else
      return HB_FALSE;
   *pd = iSign < 0 ? -d : d;
   return HB_TRUE;
}

static double hb_nd_parseNum( const char * p, HB_SIZE n, char cDec )
{
   char buf[ 80 ], * pEnd;
   HB_BOOL fQuoted;
   HB_SIZE i;
   double d;

   hb_nd_fieldTrim( &p, &n, &fQuoted );
   if( fQuoted )   /* "  12.5 " */
   {
      while( n && HB_ND_ISBLANK( *p ) ) { ++p; --n; }
      while( n && HB_ND_ISBLANK( p[ n - 1 ] ) ) --n;
   }
   if( n == 0 || n >= sizeof( buf ) )
      return HB_ND_NAN;

   for( i = 0; i < n; ++i )
      buf[ i ] = p[ i ] == cDec ? '.' : p[ i ];
   buf[ n ] = '\0';

   /* special values, independent of C library support */
   {
      const char * s = buf;
      int iSign = 1;

      if( *s == '+' || *s == '-' )
      {
         iSign = *s == '-' ? -1 : 1;
         ++s;
      }
      if( hb_stricmp( s, "nan" ) == 0 )
         return HB_ND_NAN;
      if( hb_stricmp( s, "inf" ) == 0 || hb_stricmp( s, "infinity" ) == 0 )
         return iSign * HUGE_VAL;
   }

   if( hb_nd_fastStrtod( buf, &d ) )
      return d;
   if( strchr( buf, 'x' ) || strchr( buf, 'X' ) )   /* no C99 hex floats */
      return HB_ND_NAN;
   d = strtod( buf, &pEnd );
   if( pEnd == buf || *pEnd != '\0' )
      return HB_ND_NAN;   /* not a number -> missing value */
   return d;
}

/* field as Harbour string (header) with "" unescaped */
static void hb_nd_fieldToArray( PHB_ITEM pArray, HB_SIZE nIndex, const char * p, HB_SIZE n )
{
   HB_BOOL fQuoted;

   hb_nd_fieldTrim( &p, &n, &fQuoted );
   if( fQuoted )
   {
      char * buf = ( char * ) hb_xgrab( n + 1 );
      HB_SIZE i, j = 0;

      for( i = 0; i < n; ++i )
      {
         buf[ j++ ] = p[ i ];
         if( p[ i ] == '"' && i + 1 < n && p[ i + 1 ] == '"' )
            ++i;
      }
      hb_arraySetCLPtr( pArray, nIndex, buf, j );
   }
   else
      hb_arraySetCL( pArray, nIndex, p, n );
}

/* parse text; returns HB_TRUE and sets return value or raises RTE */
static void hb_nd_parseText( const char * pText, HB_SIZE nLen, int iParBase )
{
   const char * szDelim = hb_parc( iParBase );
   const char * szDec = hb_parc( iParBase + 3 );
   PHB_ITEM pUse = hb_param( iParBase + 2, HB_IT_ARRAY );
   char cDelim = ',', cDec = '.';
   HB_SIZE nSkip = 0, nLine = 0, nCols = 0, nRows = 0, nAlloc = 0, nUse = 0, i;
   HB_SIZE * pUseIdx = NULL;
   HB_ND_FIELDS f;
   double * pData = NULL;
   PHB_ITEM pHeader = NULL;
   HB_SIZE nPos = 0;

   if( ( ! HB_ISNIL( iParBase ) && ! ( szDelim && hb_parclen( iParBase ) == 1 ) ) ||
       ( ! HB_ISNIL( iParBase + 1 ) && ! ( HB_ISNUM( iParBase + 1 ) && hb_parns( iParBase + 1 ) >= 0 ) ) ||
       ( ! HB_ISNIL( iParBase + 2 ) && ! pUse ) ||
       ( ! HB_ISNIL( iParBase + 3 ) && ! ( szDec && hb_parclen( iParBase + 3 ) == 1 ) ) )
   {
      hb_nd_errArg();
      return;
   }
   if( szDelim )
      cDelim = szDelim[ 0 ] == ' ' ? 0 : szDelim[ 0 ];
   if( szDec )
      cDec = szDec[ 0 ];
   if( cDelim && cDelim == cDec )
   {
      hb_errRT_BASE_SubstR( EG_ARG, 3012, "delimiter and decimal separator must differ", HB_ERR_FUNCNAME, HB_ERR_ARGS_BASEPARAMS );
      return;
   }
   nSkip = HB_ISNUM( iParBase + 1 ) ? ( HB_SIZE ) hb_parns( iParBase + 1 ) : 0;

   if( nLen >= 3 && ( HB_UCHAR ) pText[ 0 ] == 0xEF && ( HB_UCHAR ) pText[ 1 ] == 0xBB &&
       ( HB_UCHAR ) pText[ 2 ] == 0xBF )
      nPos = 3;

   memset( &f, 0, sizeof( f ) );

   while( nPos < nLen )
   {
      HB_SIZE nStart = nPos, nEnd, k;

      while( nPos < nLen && pText[ nPos ] != '\n' && pText[ nPos ] != '\r' )
         ++nPos;
      nEnd = nPos;
      if( nPos < nLen && pText[ nPos ] == '\r' )
         ++nPos;
      if( nPos < nLen && pText[ nPos ] == '\n' && ( nPos == nEnd || pText[ nPos - 1 ] == '\r' ) )
         ++nPos;
      ++nLine;

      if( nLine <= nSkip )
      {
         if( nLine == nSkip && HB_ISBYREF( iParBase + 4 ) )
         {
            hb_nd_splitLine( pText + nStart, nEnd - nStart, cDelim, &f );
            if( pHeader )
               hb_itemRelease( pHeader );
            pHeader = hb_itemArrayNew( f.nCount );
            for( k = 0; k < f.nCount; ++k )
               hb_nd_fieldToArray( pHeader, k + 1, f.pFields[ k ].p, f.pFields[ k ].n );
         }
         continue;
      }

      /* skip blank and comment lines */
      for( k = nStart; k < nEnd && HB_ND_ISBLANK( pText[ k ] ); ++k )
         ;
      if( k == nEnd || pText[ k ] == '#' )
         continue;

      hb_nd_splitLine( pText + nStart, nEnd - nStart, cDelim, &f );

      if( nRows == 0 && nCols == 0 )
      {
         nCols = f.nCount;
         if( pUse )
         {
            nUse = hb_arrayLen( pUse );
            pUseIdx = ( HB_SIZE * ) hb_xgrab( ( nUse ? nUse : 1 ) * sizeof( HB_SIZE ) );
            for( i = 0; i < nUse; ++i )
            {
               HB_ISIZ nc = ( hb_arrayGetType( pUse, i + 1 ) & HB_IT_NUMERIC ) ?
                            hb_arrayGetNS( pUse, i + 1 ) : 0;
               if( nc < 0 )
                  nc += ( HB_ISIZ ) nCols + 1;
               if( nc < 1 || ( HB_SIZE ) nc > nCols )
               {
                  hb_xfree( pUseIdx );
                  if( f.pFields )
                     hb_xfree( f.pFields );
                  if( pHeader )
                     hb_itemRelease( pHeader );
                  hb_errRT_BASE( EG_BOUND, 1132, "column number out of range", HB_ERR_FUNCNAME, HB_ERR_ARGS_BASEPARAMS );
                  return;
               }
               pUseIdx[ i ] = ( HB_SIZE ) nc - 1;
            }
         }
         else
            nUse = nCols;
      }
      else if( f.nCount != nCols )
      {
         char szMsg[ 96 ];

         hb_snprintf( szMsg, sizeof( szMsg ), "line %lu has %lu columns, expected %lu",
                      ( unsigned long ) nLine, ( unsigned long ) f.nCount, ( unsigned long ) nCols );
         if( pUseIdx )
            hb_xfree( pUseIdx );
         if( pData )
            hb_xfree( pData );
         hb_xfree( f.pFields );
         if( pHeader )
            hb_itemRelease( pHeader );
         hb_errRT_BASE_SubstR( EG_ARG, 3012, szMsg, HB_ERR_FUNCNAME, HB_ERR_ARGS_BASEPARAMS );
         return;
      }

      if( ( nRows + 1 ) * nUse > nAlloc )
      {
         nAlloc = nAlloc ? nAlloc * 2 : 1024;
         while( nAlloc < ( nRows + 1 ) * nUse )
            nAlloc *= 2;
         pData = ( double * ) hb_xrealloc( pData, nAlloc * sizeof( double ) );
      }
      for( i = 0; i < nUse; ++i )
      {
         HB_ND_FIELD * fld = &f.pFields[ pUseIdx ? pUseIdx[ i ] : i ];
         pData[ nRows * nUse + i ] = hb_nd_parseNum( fld->p, fld->n, cDec );
      }
      ++nRows;
   }

   {
      PHB_ITEM pItem;
      PHB_NDARRAY pRes = hb_nd_new2( nRows, nRows ? nUse : 0, HB_FALSE, &pItem );

      if( nRows && nUse )
         memcpy( pRes->pData, pData, nRows * nUse * sizeof( double ) );
      hb_itemReturnRelease( pItem );
   }
   if( HB_ISBYREF( iParBase + 4 ) )
   {
      if( ! pHeader )
         pHeader = hb_itemArrayNew( 0 );
      hb_itemParamStoreForward( ( HB_USHORT ) ( iParBase + 4 ), pHeader );
   }
   if( pHeader )
      hb_itemRelease( pHeader );
   if( pUseIdx )
      hb_xfree( pUseIdx );
   if( pData )
      hb_xfree( pData );
   if( f.pFields )
      hb_xfree( f.pFields );
}

HB_FUNC( ND_FROMTEXT )
{
   if( HB_ISCHAR( 1 ) )
   {
      HB_ND_FPU_SAVE();
      hb_nd_parseText( hb_parc( 1 ), hb_parclen( 1 ), 2 );
      HB_ND_FPU_RESTORE();
   }
   else
      hb_nd_errArg();
}

HB_FUNC( ND_LOADTXT )
{
   if( HB_ISCHAR( 1 ) )
   {
      HB_SIZE nSize = 0;
      HB_BYTE * pBuf = hb_fileLoad( hb_parc( 1 ), 0, &nSize );

      if( pBuf )
      {
         HB_ND_FPU_SAVE();
         hb_nd_parseText( ( const char * ) pBuf, nSize, 2 );
         HB_ND_FPU_RESTORE();
         hb_xfree( pBuf );
      }
      else
         hb_ret();
   }
   else
      hb_nd_errArg();
}

/* ------------------------------------------------------------------ */
/* writing                                                             */
/* ------------------------------------------------------------------ */

typedef struct
{
   char *  p;
   HB_SIZE n;
   HB_SIZE nAlloc;
}
HB_ND_BUF;

static void hb_nd_bufAdd( HB_ND_BUF * b, const char * s, HB_SIZE n )
{
   if( b->n + n + 1 > b->nAlloc )
   {
      b->nAlloc = ( b->nAlloc + n + 1 ) * 2;
      b->p = ( char * ) hb_xrealloc( b->p, b->nAlloc );
   }
   memcpy( b->p + b->n, s, n );
   b->n += n;
}

/* shortest %g text which reads back exactly */
static int hb_nd_fmtNum( double d, char * buf, char cDec )
{
   int iLen, iPrec, i;

   if( d != d )
   {
      memcpy( buf, "nan", 4 );
      return 3;
   }
   if( d - d != 0 )
   {
      memcpy( buf, d > 0 ? "inf" : "-inf", d > 0 ? 4 : 5 );
      return d > 0 ? 3 : 4;
   }
   /* fast exact path: smallest k with v * 10^k integral (< 2^53) whose
    * decimal m / 10^k reads back as exactly v - printed with own code */
   {
      double a = d < 0 ? -d : d;
      int k;

      for( k = 0; HB_ND_FAST_NUM && k <= 17 && a * s_dPow10[ k ] < HB_ND_2P53; ++k )
      {
         double m = floor( a * s_dPow10[ k ] + 0.5 );   /* nearest integer */

         if( m / s_dPow10[ k ] == a )
         {
            char dig[ 24 ];
            HB_U64 u = ( HB_U64 ) m;
            int nd = 0, iOut = 0, j;

            do
            {
               dig[ nd++ ] = ( char ) ( '0' + ( int ) ( u % 10 ) );
               u /= 10;
            }
            while( u );
            while( nd <= k )        /* leading zeros: 0.05 */
               dig[ nd++ ] = '0';
            if( d < 0 && a != 0 )
               buf[ iOut++ ] = '-';
            for( j = nd - 1; j >= 0; --j )
            {
               buf[ iOut++ ] = dig[ j ];
               if( j == k && k > 0 )
                  buf[ iOut++ ] = cDec;
            }
            buf[ iOut ] = '\0';
            return iOut;
         }
      }
   }
   for( iPrec = 15; iPrec <= 17; ++iPrec )
   {
      iLen = sprintf( buf, "%.*g", iPrec, d );
      if( iPrec == 17 || strtod( buf, NULL ) == d )
         break;
   }
   if( cDec != '.' )
      for( i = 0; i < iLen; ++i )
         if( buf[ i ] == '.' )
            buf[ i ] = cDec;
   return iLen;
}

static HB_BOOL hb_nd_toText( int iArr, int iDelim, int iDec, int iHeader, HB_ND_BUF * b )
{
   PHB_NDARRAY pArr = hb_nd_param( iArr );
   const char * szDelim = hb_parc( iDelim );
   const char * szDec = hb_parc( iDec );
   PHB_ITEM pHeader = hb_param( iHeader, HB_IT_ARRAY );
   char cDelim = szDelim && *szDelim ? szDelim[ 0 ] : ',';
   char cDec = szDec && *szDec ? szDec[ 0 ] : '.';
   HB_SIZE nRows, nCols, r, c;
   char num[ 40 ];

   if( ! pArr || pArr->iDim > 2 || ( ! HB_ISNIL( iDelim ) && ! szDelim ) ||
       ( ! HB_ISNIL( iDec ) && ! szDec ) || ( ! HB_ISNIL( iHeader ) && ! pHeader ) ||
       cDelim == cDec )
      return HB_FALSE;

   nRows = pArr->shape[ 0 ];
   nCols = pArr->iDim == 2 ? pArr->shape[ 1 ] : 1;

   if( pHeader )
   {
      HB_SIZE nH = hb_arrayLen( pHeader );

      for( c = 0; c < nH; ++c )
      {
         const char * s = hb_arrayGetCPtr( pHeader, c + 1 );
         HB_SIZE n = hb_arrayGetCLen( pHeader, c + 1 ), k;

         if( c )
            hb_nd_bufAdd( b, &cDelim, 1 );
         if( memchr( s, cDelim, n ) || memchr( s, '"', n ) || memchr( s, '\n', n ) )
         {
            hb_nd_bufAdd( b, "\"", 1 );
            for( k = 0; k < n; ++k )
            {
               hb_nd_bufAdd( b, s + k, 1 );
               if( s[ k ] == '"' )
                  hb_nd_bufAdd( b, "\"", 1 );
            }
            hb_nd_bufAdd( b, "\"", 1 );
         }
         else
            hb_nd_bufAdd( b, s, n );
      }
      hb_nd_bufAdd( b, "\n", 1 );
   }

   for( r = 0; r < nRows; ++r )
   {
      for( c = 0; c < nCols; ++c )
      {
         if( c )
            hb_nd_bufAdd( b, &cDelim, 1 );
         hb_nd_bufAdd( b, num, ( HB_SIZE ) hb_nd_fmtNum( pArr->pData[ r * nCols + c ], num, cDec ) );
      }
      hb_nd_bufAdd( b, "\n", 1 );
   }
   return HB_TRUE;
}

HB_FUNC( ND_TOTEXT )
{
   HB_ND_BUF b;
   HB_BOOL fOk;

   memset( &b, 0, sizeof( b ) );
   {
      HB_ND_FPU_SAVE();
      fOk = hb_nd_toText( 1, 2, 3, 4, &b );
      HB_ND_FPU_RESTORE();
   }
   if( fOk )
   {
      if( b.p )
      {
         b.p[ b.n ] = '\0';
         hb_retclen_buffer( b.p, b.n );
      }
      else
         hb_retc_null();
   }
   else
   {
      if( b.p )
         hb_xfree( b.p );
      hb_nd_errArg();
   }
}

HB_FUNC( ND_SAVETXT )
{
   HB_ND_BUF b;
   HB_BOOL fOk = HB_FALSE;

   memset( &b, 0, sizeof( b ) );
   if( HB_ISCHAR( 1 ) )
   {
      HB_ND_FPU_SAVE();
      fOk = hb_nd_toText( 2, 3, 4, 5, &b );
      HB_ND_FPU_RESTORE();
   }
   if( fOk )
   {
      PHB_FILE pFile = hb_fileExtOpen( hb_parc( 1 ), NULL,
                                       FO_WRITE | FO_EXCLUSIVE | FXO_TRUNCATE |
                                       FXO_SHARELOCK, NULL, NULL );
      HB_BOOL fWritten = HB_FALSE;

      if( pFile )
      {
         fWritten = b.n == 0 || hb_fileWrite( pFile, b.p, b.n, -1 ) == b.n;
         hb_fileClose( pFile );
      }
      hb_retl( fWritten );
   }
   else
      hb_nd_errArg();
   if( b.p )
      hb_xfree( b.p );
}
