/*
 * I/O driver for XORing files
 *
 * Copyright 2021 Francesco Perillo
 *           2027 Aleksander Czajczynski (C89, dynamic buffer, settable "key")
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

/* this has to be declared before hbapifs.h is included */
#define _HB_FILE_IMPLEMENTATION_

#include "hbapi.h"
#include "hbapifs.h"
#include "hbapierr.h"
#include "hbapiitm.h"
#include "hbinit.h"

typedef struct _HB_FILE
{
   const HB_FILE_FUNCS * pFuncs;
   PHB_FILE       pFile;

   HB_MAXINT      nTimeout;
   int            iMode;
   int            iKey;
}
HB_FILE;

#define _PHB_FILE     pFile->pFile

/* maximum size of data encoded and written in one call */
#define HB_XORIO_BLOCKSIZE    65536

/* XOR key can be set in file name: "XOR<n>:" or for open file by
 *    hb_vfConfig( pFile, HB_VF_PORT, <n> )
 * 1 - 255: constant value used for each byte
 *       0: the value depends on position in the file
 */
#define HB_XORIO_KEYPOS       0
#define HB_XORIO_KEYDEFAULT   42
#define HB_XORIO_KEYMAX       255
#define HB_XORIO_KEYWRONG     -1

static PHB_FILE s_filexorNew( PHB_FILE pFile, int iMode, int iKey );

static const char * s_xorio_name( const char * pszFileName, int * piKey )
{
   if( HB_TOUPPER( pszFileName[ 0 ] ) == 'X' &&
       HB_TOUPPER( pszFileName[ 1 ] ) == 'O' &&
       HB_TOUPPER( pszFileName[ 2 ] ) == 'R' )
   {
      const char * ptr = pszFileName + 3;
      int iKey = HB_XORIO_KEYDEFAULT;

      if( HB_ISDIGIT( *ptr ) )
      {
         iKey = 0;
         do
         {
            if( iKey != HB_XORIO_KEYWRONG )
               iKey = iKey * 10 + ( *ptr - '0' );
            if( iKey > HB_XORIO_KEYMAX )
               iKey = HB_XORIO_KEYWRONG;
            ++ptr;
         }
         while( HB_ISDIGIT( *ptr ) );
      }
      if( *ptr == ':' )
      {
         /* wrong keys are also accepted here to not create regular
          * files with unencoded data, they are refused by open method
          */
         if( piKey )
            *piKey = iKey;
         pszFileName = ptr + 1;
      }
   }
   return pszFileName;
}

/* files with different keys cannot be renamed or linked */
static HB_BOOL s_xorio_samekey( const char * pszFile1, const char * pszFile2 )
{
   int iKey1 = HB_XORIO_KEYDEFAULT, iKey2 = HB_XORIO_KEYDEFAULT;

   if( s_xorio_name( pszFile1, &iKey1 ) != pszFile1 &&
       s_xorio_name( pszFile2, &iKey2 ) != pszFile2 && iKey1 != iKey2 )
   {
      hb_fsSetError( HB_FILE_ERR_UNSUPPORTED );
      return HB_FALSE;
   }
   return HB_TRUE;
}

/*
 * file methods
 */

static HB_BOOL s_fileAccept( PHB_FILE_FUNCS pFuncs, const char * pszFileName )
{
   HB_SYMBOL_UNUSED( pFuncs );

   return s_xorio_name( pszFileName, NULL ) != pszFileName;
}

static HB_BOOL s_fileExists( PHB_FILE_FUNCS pFuncs, const char * pszFileName, char * pRetPath )
{
   const char * pszName;
   HB_BOOL fResult;

   HB_SYMBOL_UNUSED( pFuncs );

   pszName = s_xorio_name( pszFileName, NULL );
   if( pRetPath )
   {
      char * pszNameBuf = ( char * ) hb_xgrab( HB_PATH_MAX );
      int iPref = ( int ) ( pszName - pszFileName );

      fResult = hb_fileExists( pszName, pszNameBuf );
      if( pRetPath != pszFileName )
         memcpy( pRetPath, pszFileName, iPref );
      hb_strncpy( pRetPath + iPref, pszNameBuf, HB_PATH_MAX - 1 - iPref );
      hb_xfree( pszNameBuf );
   }
   else
      fResult = hb_fileExists( pszName, NULL );

   return fResult;
}

static HB_BOOL s_fileDelete( PHB_FILE_FUNCS pFuncs, const char * pszFileName )
{
   HB_SYMBOL_UNUSED( pFuncs );

   return hb_fileDelete( s_xorio_name( pszFileName, NULL ) );
}

static HB_BOOL s_fileRename( PHB_FILE_FUNCS pFuncs, const char * pszName, const char * pszNewName )
{
   HB_SYMBOL_UNUSED( pFuncs );

   return s_xorio_samekey( pszName, pszNewName ) &&
          hb_fileRename( s_xorio_name( pszName, NULL ),
                         s_xorio_name( pszNewName, NULL ) );
}

static HB_BOOL s_fileCopy( PHB_FILE_FUNCS pFuncs, const char * pszSrcFile, const char * pszDstFile )
{
   int iSrcKey = HB_XORIO_KEYDEFAULT, iDstKey = HB_XORIO_KEYDEFAULT;
   const char * pszSrc = s_xorio_name( pszSrcFile, &iSrcKey ),
              * pszDst = s_xorio_name( pszDstFile, &iDstKey );

   HB_SYMBOL_UNUSED( pFuncs );

   /* if both files are encoded in the same way then raw data can be copied */
   if( pszSrc != pszSrcFile && pszDst != pszDstFile && iSrcKey == iDstKey &&
       iSrcKey != HB_XORIO_KEYWRONG )
      return hb_fileCopy( pszSrc, pszDst );
   else
      return hb_fsCopy( pszSrcFile, pszDstFile );
}

static HB_BOOL s_fileDirExists( PHB_FILE_FUNCS pFuncs, const char * pszDirName )
{
   HB_SYMBOL_UNUSED( pFuncs );

   return hb_fileDirExists( s_xorio_name( pszDirName, NULL ) );
}

static HB_BOOL s_fileDirMake( PHB_FILE_FUNCS pFuncs, const char * pszDirName )
{
   HB_SYMBOL_UNUSED( pFuncs );

   return hb_fileDirMake( s_xorio_name( pszDirName, NULL ) );
}

static HB_BOOL s_fileDirRemove( PHB_FILE_FUNCS pFuncs, const char * pszDirName )
{
   HB_SYMBOL_UNUSED( pFuncs );

   return hb_fileDirRemove( s_xorio_name( pszDirName, NULL ) );
}

static double s_fileDirSpace( PHB_FILE_FUNCS pFuncs, const char * pszDirName, HB_USHORT uiType )
{
   HB_SYMBOL_UNUSED( pFuncs );

   return hb_fileDirSpace( s_xorio_name( pszDirName, NULL ), uiType );
}

static PHB_ITEM s_fileDirectory( PHB_FILE_FUNCS pFuncs, const char * pszDirSpec, const char * pszAttr )
{
   HB_SYMBOL_UNUSED( pFuncs );

   return hb_fileDirectory( s_xorio_name( pszDirSpec, NULL ), pszAttr );
}

static HB_BOOL s_fileTimeGet( PHB_FILE_FUNCS pFuncs, const char * pszFileName, long * plJulian, long * plMillisec )
{
   HB_SYMBOL_UNUSED( pFuncs );

   return hb_fileTimeGet( s_xorio_name( pszFileName, NULL ), plJulian, plMillisec );
}

static HB_BOOL s_fileTimeSet( PHB_FILE_FUNCS pFuncs, const char * pszFileName, long lJulian, long lMillisec )
{
   HB_SYMBOL_UNUSED( pFuncs );

   return hb_fileTimeSet( s_xorio_name( pszFileName, NULL ), lJulian, lMillisec );
}

static HB_BOOL s_fileAttrGet( PHB_FILE_FUNCS pFuncs, const char * pszFileName, HB_FATTR * pnAttr )
{
   HB_SYMBOL_UNUSED( pFuncs );

   return hb_fileAttrGet( s_xorio_name( pszFileName, NULL ), pnAttr );
}

static HB_BOOL s_fileAttrSet( PHB_FILE_FUNCS pFuncs, const char * pszFileName, HB_FATTR nAttr )
{
   HB_SYMBOL_UNUSED( pFuncs );

   return hb_fileAttrSet( s_xorio_name( pszFileName, NULL ), nAttr );
}

static HB_BOOL s_fileLink( PHB_FILE_FUNCS pFuncs, const char * pszExisting, const char * pszNewName )
{
   HB_SYMBOL_UNUSED( pFuncs );

   return s_xorio_samekey( pszExisting, pszNewName ) &&
          hb_fileLink( s_xorio_name( pszExisting, NULL ),
                       s_xorio_name( pszNewName, NULL ) );
}

static HB_BOOL s_fileLinkSym( PHB_FILE_FUNCS pFuncs, const char * pszTarget, const char * pszNewName )
{
   HB_SYMBOL_UNUSED( pFuncs );

   return s_xorio_samekey( pszTarget, pszNewName ) &&
          hb_fileLinkSym( s_xorio_name( pszTarget, NULL ),
                          s_xorio_name( pszNewName, NULL ) );
}

static char * s_fileLinkRead( PHB_FILE_FUNCS pFuncs, const char * pszFileName )
{
   HB_SYMBOL_UNUSED( pFuncs );

   return hb_fileLinkRead( s_xorio_name( pszFileName, NULL ) );
}

static PHB_FILE s_fileOpen( PHB_FILE_FUNCS pFuncs, const char * pszFileName,
                            const char * pszDefExt, HB_FATTR nExFlags,
                            const char * pPaths, PHB_ITEM pError )
{
   char * pszNameBuf = NULL;
   int iKey = HB_XORIO_KEYDEFAULT;
   const char * pszName = s_xorio_name( pszFileName, &iKey );
   int iPref = ( int ) ( pszName - pszFileName );
   PHB_FILE pFile;

   HB_SYMBOL_UNUSED( pFuncs );

   if( iKey == HB_XORIO_KEYWRONG )
   {
      hb_fsSetError( HB_FILE_ERR_UNSUPPORTED );
      return NULL;
   }

   if( ( nExFlags & FXO_COPYNAME ) != 0 )
      pszName = pszNameBuf = hb_strncpy( ( char * ) hb_xgrab( HB_PATH_MAX ),
                                         pszName, HB_PATH_MAX - 1 );

   pFile = hb_fileExtOpen( pszName, pszDefExt, nExFlags, pPaths, pError );

   if( ( nExFlags & FXO_COPYNAME ) != 0 )
   {
      if( pFile )
         hb_strncpy( ( char * ) HB_UNCONST( pszFileName + iPref ), pszNameBuf,
                     HB_PATH_MAX - 1 - iPref );
      hb_xfree( pszNameBuf );
   }

   return s_filexorNew( pFile, nExFlags & ( FO_READ | FO_WRITE | FO_READWRITE ), iKey );
}

static void s_fileClose( PHB_FILE pFile )
{
   _PHB_FILE->pFuncs->Close( _PHB_FILE );

   hb_xfree( pFile );
}

static HB_BOOL s_fileLock( PHB_FILE pFile, HB_FOFFSET nStart, HB_FOFFSET nLen,
                           int iType )
{
   return _PHB_FILE->pFuncs->Lock( _PHB_FILE, nStart, nLen, iType );
}

static int s_fileLockTest( PHB_FILE pFile, HB_FOFFSET nStart, HB_FOFFSET nLen,
                           int iType )
{
   return _PHB_FILE->pFuncs->LockTest( _PHB_FILE, nStart, nLen, iType );
}

static void s_xorio_xor( PHB_FILE pFile, HB_BYTE * pDst, const HB_BYTE * pSrc,
                         HB_SIZE nSize, HB_FOFFSET nOffset )
{
   if( pFile->iKey == HB_XORIO_KEYPOS )
   {
      int iPos = ( int ) ( nOffset % 251 );

      while( nSize-- )
      {
         *pDst++ = ( HB_BYTE ) ( *pSrc++ ^ ( ( iPos * 167 + 91 ) & 0xFF ) );
         if( ++iPos == 251 )
            iPos = 0;
      }
   }
   else
   {
      while( nSize-- )
         *pDst++ = ( HB_BYTE ) ( *pSrc++ ^ pFile->iKey );
   }
}

/* current file position, it's necessary only for keys which depend on it */
static HB_FOFFSET s_xorio_pos( PHB_FILE pFile )
{
   return pFile->iKey == HB_XORIO_KEYPOS ?
          _PHB_FILE->pFuncs->Seek( _PHB_FILE, 0, FS_RELATIVE ) : 0;
}

static HB_SIZE s_fileRead( PHB_FILE pFile, void * buffer, HB_SIZE nSize,
                           HB_MAXINT nTimeout )
{
   HB_SIZE nResult = 0;

   if( pFile->iMode != FO_WRITE )
   {
      HB_FOFFSET nOffset = s_xorio_pos( pFile );

      if( nTimeout == -1 )
         nTimeout = pFile->nTimeout;

      nResult = _PHB_FILE->pFuncs->Read( _PHB_FILE, buffer, nSize, nTimeout );
      if( nResult != ( HB_SIZE ) FS_ERROR )
         s_xorio_xor( pFile, ( HB_BYTE * ) buffer, ( const HB_BYTE * ) buffer,
                      nResult, nOffset );
   }
   else
      hb_fsSetError( HB_FILE_ERR_UNSUPPORTED );

   return nResult;
}

/* Caller's data cannot be modified so it has to be encoded in separate buffer.
 * It's allocated for each call because the same file handle can be used by
 * many threads simultaneously.
 */
static HB_SIZE s_xorio_write( PHB_FILE pFile, const void * buffer, HB_SIZE nSize,
                              HB_FOFFSET nOffset, HB_MAXINT nTimeout, HB_BOOL fAt )
{
   HB_BYTE * pBuffer = ( HB_BYTE * ) hb_xgrab( HB_MIN( nSize, HB_XORIO_BLOCKSIZE ) + 1 );
   HB_SIZE nDone = 0, nPart, nResult;

   if( ! fAt )
      nOffset = s_xorio_pos( pFile );

   /* empty writes are also passed to the next driver */
   do
   {
      nPart = HB_MIN( nSize - nDone, HB_XORIO_BLOCKSIZE );
      s_xorio_xor( pFile, pBuffer, ( const HB_BYTE * ) buffer + nDone, nPart,
                   nOffset + ( HB_FOFFSET ) nDone );
      if( fAt )
         nResult = _PHB_FILE->pFuncs->WriteAt( _PHB_FILE, pBuffer, nPart,
                                               nOffset + ( HB_FOFFSET ) nDone );
      else
         nResult = _PHB_FILE->pFuncs->Write( _PHB_FILE, pBuffer, nPart, nTimeout );
      if( nResult == ( HB_SIZE ) FS_ERROR )
      {
         if( nDone == 0 )
            nDone = nResult;
         break;
      }
      nDone += nResult;
   }
   while( nResult == nPart && nDone < nSize );

   hb_xfree( pBuffer );

   return nDone;
}

static HB_SIZE s_fileWrite( PHB_FILE pFile, const void * buffer, HB_SIZE nSize,
                            HB_MAXINT nTimeout )
{
   if( pFile->iMode != FO_READ )
      return s_xorio_write( pFile, buffer, nSize, 0,
                            nTimeout == -1 ? pFile->nTimeout : nTimeout, HB_FALSE );

   hb_fsSetError( HB_FILE_ERR_UNSUPPORTED );
   return 0;
}

static HB_SIZE s_fileReadAt( PHB_FILE pFile, void * buffer, HB_SIZE nSize,
                             HB_FOFFSET nOffset )
{
   HB_SIZE nResult = 0;

   if( pFile->iMode != FO_WRITE )
   {
      nResult = _PHB_FILE->pFuncs->ReadAt( _PHB_FILE, buffer, nSize, nOffset );
      if( nResult != ( HB_SIZE ) FS_ERROR )
         s_xorio_xor( pFile, ( HB_BYTE * ) buffer, ( const HB_BYTE * ) buffer,
                      nResult, nOffset );
   }
   else
      hb_fsSetError( HB_FILE_ERR_UNSUPPORTED );

   return nResult;
}

static HB_SIZE s_fileWriteAt( PHB_FILE pFile, const void * buffer, HB_SIZE nSize,
                              HB_FOFFSET nOffset )
{
   if( pFile->iMode != FO_READ )
      return s_xorio_write( pFile, buffer, nSize, nOffset, 0, HB_TRUE );

   hb_fsSetError( HB_FILE_ERR_UNSUPPORTED );
   return 0;
}

static HB_BOOL s_fileTruncAt( PHB_FILE pFile, HB_FOFFSET nOffset )
{
   return _PHB_FILE->pFuncs->TruncAt( _PHB_FILE, nOffset );
}

static HB_FOFFSET s_fileSeek( PHB_FILE pFile, HB_FOFFSET nOffset,
                              HB_USHORT uiFlags )
{
   return _PHB_FILE->pFuncs->Seek( _PHB_FILE, nOffset, uiFlags );
}

static HB_FOFFSET s_fileSize( PHB_FILE pFile )
{
   return _PHB_FILE->pFuncs->Size( _PHB_FILE );
}

static HB_BOOL s_fileEof( PHB_FILE pFile )
{
   return _PHB_FILE->pFuncs->Eof( _PHB_FILE );
}

static void s_fileFlush( PHB_FILE pFile, HB_BOOL fDirty )
{
   _PHB_FILE->pFuncs->Flush( _PHB_FILE, fDirty );
}

static void s_fileCommit( PHB_FILE pFile )
{
   _PHB_FILE->pFuncs->Commit( _PHB_FILE );
}

static HB_BOOL s_fileConfigure( PHB_FILE pFile, int iIndex, PHB_ITEM pValue )
{
   switch( iIndex )
   {
      case HB_VF_TIMEOUT:
      {
         HB_MAXINT nTimeout = pFile->nTimeout;

         if( HB_IS_NUMERIC( pValue ) )
            pFile->nTimeout = hb_itemGetNInt( pValue );
         hb_itemPutNInt( pValue, nTimeout );
         return HB_TRUE;
      }
      case HB_VF_PORT:
      {
         int iKey = pFile->iKey;

         if( HB_IS_NUMERIC( pValue ) )
         {
            int iNewKey = hb_itemGetNI( pValue );

            if( iNewKey < 0 || iNewKey > HB_XORIO_KEYMAX )
            {
               hb_fsSetError( HB_FILE_ERR_UNSUPPORTED );
               return HB_FALSE;
            }
            pFile->iKey = iNewKey;
         }
         hb_itemPutNI( pValue, iKey );
         return HB_TRUE;
      }
      case HB_VF_SHUTDOWN:
         hb_itemPutNI( pValue, pFile->iMode );
         return HB_TRUE;

      case HB_VF_RDHANDLE:
      case HB_VF_WRHANDLE:
         hb_itemPutNInt( pValue, _PHB_FILE->pFuncs->Handle( _PHB_FILE ) );
         return HB_TRUE;

      case HB_VF_IONAME:
      {
         const char * pszNext = NULL;
         char szPref[ 16 ];

         if( pFile->iKey == HB_XORIO_KEYDEFAULT )
            hb_strncpy( szPref, "XOR:", sizeof( szPref ) - 1 );
         else
            hb_snprintf( szPref, sizeof( szPref ), "XOR%d:", pFile->iKey );

         if( _PHB_FILE->pFuncs->Configure( _PHB_FILE, iIndex, pValue ) )
         {
            pszNext = hb_itemGetCPtr( pValue );
            if( *pszNext == '\0' )
               pszNext = NULL;
         }
         hb_itemPutCPtr( pValue, hb_xstrcpy( NULL, szPref, pszNext, NULL ) );
         return HB_TRUE;
      }
   }

   return _PHB_FILE->pFuncs->Configure( _PHB_FILE, iIndex, pValue );
}

static HB_FHANDLE s_fileHandle( PHB_FILE pFile )
{
   return pFile ? _PHB_FILE->pFuncs->Handle( _PHB_FILE ) : FS_ERROR;
}

static const HB_FILE_FUNCS s_fileFuncs =
{
   s_fileAccept,

   s_fileExists,
   s_fileDelete,
   s_fileRename,
   s_fileCopy,

   s_fileDirExists,
   s_fileDirMake,
   s_fileDirRemove,
   s_fileDirSpace,
   s_fileDirectory,

   s_fileTimeGet,
   s_fileTimeSet,
   s_fileAttrGet,
   s_fileAttrSet,

   s_fileLink,
   s_fileLinkSym,
   s_fileLinkRead,

   s_fileOpen,
   s_fileClose,
   s_fileLock,
   s_fileLockTest,
   s_fileRead,
   s_fileWrite,
   s_fileReadAt,
   s_fileWriteAt,
   s_fileTruncAt,
   s_fileSeek,
   s_fileSize,
   s_fileEof,
   s_fileFlush,
   s_fileCommit,
   s_fileConfigure,
   s_fileHandle
};

static PHB_FILE s_filexorNew( PHB_FILE pFile, int iMode, int iKey )
{
   if( pFile )
   {
      PHB_FILE pFileXOR = ( PHB_FILE ) hb_xgrabz( sizeof( HB_FILE ) );

      pFileXOR->pFuncs = &s_fileFuncs;
      pFileXOR->pFile = pFile;
      pFileXOR->nTimeout = -1;
      pFileXOR->iMode = iMode;
      pFileXOR->iKey = iKey;

      pFile = pFileXOR;
   }
   return pFile;
}

HB_FUNC( HB_XORIO ) { ; }

HB_CALL_ON_STARTUP_BEGIN( _hb_file_xorio_init_ )
   hb_fileRegisterFull( &s_fileFuncs );
HB_CALL_ON_STARTUP_END( _hb_file_xorio_init_ )

#if defined( HB_PRAGMA_STARTUP )
   #pragma startup _hb_file_xorio_init_
#elif defined( HB_DATASEG_STARTUP )
   #define HB_DATASEG_BODY  HB_DATASEG_FUNC( _hb_file_xorio_init_ )
   #include "hbiniseg.h"
#endif
