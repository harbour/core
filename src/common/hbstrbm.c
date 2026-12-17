/*
 * Turbo Boyer-Moore (Crochemore) string search
 *    Based on this code:
 *       https://web.archive.org/web/www-igm.univ-mlv.fr/~lecroq/string/node15.html
 *    Authors:
 *       Christian Charras, Thierry Lecroq
 *
 * Copyright 2010 Viktor Szakats (vszakats.net/harbour)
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

#include "hbapi.h"

#define ASIZE  ( UCHAR_MAX + 1 )  /* one entry per byte value 0..UCHAR_MAX */

/*
 * hb_strAtTBM() rough comparison -- hb_strAt() time divided by fixed TBM time:
 * needle   256 B   1 KB   4 KB   16 KB   64 KB   1 MB
 *     16    0.68   0.90   1.14    1.23    1.73   1.65
 *     32    0.58   1.19   1.45    1.82    2.62   3.02
 *     64    0.76   2.10   3.09    3.09    3.76   ----
 */

static void preBmBc( const char * needle, HB_ISIZ m, HB_ISIZ bmBc[] )
{
   HB_ISIZ i;

   for( i = 0; i < ASIZE; ++i )
      bmBc[ i ] = m;
   for( i = 0; i < m - 1; ++i )
      bmBc[ ( HB_UCHAR ) needle[ i ] ] = m - i - 1;
}

static void suffixes( const char * needle, HB_ISIZ m, HB_ISIZ * suff )
{
   HB_ISIZ f, g, i;

   f = 0; /* NOTE: Fix added by me [vszakats] */
   suff[ m - 1 ] = m;
   g = m - 1;
   for( i = m - 2; i >= 0; --i )
   {
      if( i > g && suff[ i + m - 1 - f ] < i - g )
         suff[ i ] = suff[ i + m - 1 - f ];
      else
      {
         if( i < g )
            g = i;
         f = i;
         while( g >= 0 && needle[ g ] == needle[ g + m - 1 - f ] )
            --g;
         suff[ i ] = f - g;
      }
   }
}

static void preBmGs( const char * needle, HB_ISIZ m, HB_ISIZ bmGs[] )
{
   HB_ISIZ i, j;
   HB_ISIZ * suff = ( HB_ISIZ * ) hb_xgrab( m * sizeof( HB_ISIZ ) );

   suffixes( needle, m, suff );

   for( i = 0; i < m; ++i )
      bmGs[ i ] = m;

   j = 0;

   for( i = m - 1; i >= 0; --i )
      if( suff[ i ] == i + 1 )
         for( ; j < m - 1 - i; ++j )
            if( bmGs[ j ] == m )
               bmGs[ j ] = m - 1 - i;

   for( i = 0; i <= m - 2; ++i )
      bmGs[ m - 1 - suff[ i ] ] = m - 1 - i;

   hb_xfree( suff );
}

HB_ISIZ hb_strAtTBM( const char * needle, HB_ISIZ m, const char * haystack, HB_ISIZ n )
{
   HB_ISIZ r = 0;
   HB_ISIZ bcShift, j, shift, u, v, turboShift;
   HB_ISIZ bmBc[ ASIZE ];
   HB_ISIZ * bmGs;

   /* empty needle would make suffixes() write suff[ -1 ] */
   if( m <= 0 || n < m )
      return 0;

   bmGs = ( HB_ISIZ * ) hb_xgrab( m * sizeof( HB_ISIZ ) );

   /* Preprocessing */
   preBmGs( needle, m, bmGs );
   preBmBc( needle, m, bmBc );

   /* Searching */
   j = u = 0;
   shift = m;
   while( j <= n - m )
   {
      HB_ISIZ i = m - 1;
      while( i >= 0 && needle[ i ] == haystack[ i + j ] )
      {
         --i;
         if( u != 0 && i == m - 1 - shift )
            i -= u;
      }

      if( i < 0 )
      {
         r = j + 1;
         break;
#if 0 /* To continue search */
         shift = bmGs[ 0 ];
         u = m - shift;
#endif
      }
      else
      {
         v = m - 1 - i;
         turboShift = u - v;
         bcShift = bmBc[ ( HB_UCHAR ) haystack[ i + j ] ] - m + 1 + i;
         shift = HB_MAX( turboShift, bcShift );
         shift = HB_MAX( shift, bmGs[ i ] );
         if( shift == bmGs[ i ] )
            u = HB_MIN( m - shift, v );
         else
         {
            /* NOTE: The original code also applied
                        if( turboShift < bcShift )
                           shift = HB_MAX( shift, u + 1 );
                     here. That floor is unsound: it can skip a real
                     occurrence when the remembered factor u is a prefix
                     of the needle, e.g.
                        hb_strAtTBM( "dccacdcc", 8, "abcbadccdccacdcc", 16 )
                     returned 0 instead of 9. See MDEV-42279. */
            u = 0;
         }
      }
      j += shift;
   }

   hb_xfree( bmGs );

   return r;
}
