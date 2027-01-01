/*
 * SQLite3 VFS driver redirecting file access to Harbour FILE IO API
 * (hb_file*() functions), so databases can be stored using any
 * registered IO driver, i.e. netio or custom encryption drivers
 *
 * Copyright 2026-2027 Aleksander Czajczynski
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
 * Database is opened by VFS name "harbour":
 *
 *    hb_sqlite3_vfs_register()
 *    db := sqlite3_open_v2( "xor:/path/data.db", nFlags, "harbour" )
 * or
 *    db := sqlite3_open_v2( "file:xor:/path/data.db?vfs=harbour", ;
 *                           hb_bitOr( nFlags, SQLITE_OPEN_URI ) )
 *
 * Requirements for IO drivers: Open, Close, Exists, Delete, ReadAt,
 * WriteAt, TruncAt, Size, Commit, Lock and LockTest methods which work
 * with any offset and size. Locks have to be real ones and they are set
 * over 1GB offset, usually after the end of file.
 *
 * Drivers which modify data in blocks bigger than 4096 bytes need
 * "sector=<nBlockSize>" URI parameter, otherwise power loss can damage
 * data which is not covered by SQLite journal.
 *
 * SQLite temporary files are never written to disk. They do not have names
 * so it's not possible to find the IO driver used by the database and saving
 * them as regular files would expose the content of encrypted databases.
 *
 * WAL mode is not supported (no shared memory in FILE IO API), except
 * PRAGMA locking_mode=EXCLUSIVE which does not need it.
 */

#include "sqlite3.h"

#include "hbapi.h"
#include "hbapifs.h"
#include "hbapiitm.h"
#include "hbapistr.h"
#include "hbset.h"
#include "hbvm.h"

#include "hbsqlvfs.h"

#if SQLITE_VERSION_NUMBER >= 3007000

#define HB_SQLVFS_NAME        "harbour"

/* the same lock offsets as in native SQLite VFSes */
#define HB_SQLVFS_PENDING     ( ( HB_FOFFSET ) 0x40000000 )
#define HB_SQLVFS_RESERVED    ( HB_SQLVFS_PENDING + 1 )
#define HB_SQLVFS_SHARED      ( HB_SQLVFS_PENDING + 2 )
#define HB_SQLVFS_SHAREDSIZE  510

#define HB_SQLVFS_SECTOR      4096
#define HB_SQLVFS_SECTORMAX   65536
#define HB_SQLVFS_RETRY       5

/* ERROR_HANDLE_EOF, in MS-Windows it's set when data is read after EOF */
#define HB_SQLVFS_ERR_EOF     38

#define HB_SQLVFS_CHUNK       65536

typedef struct
{
   sqlite3_file   base;       /* must be the first one */
   /* regular files */
   PHB_FILE       pFile;
   PHB_ITEM       pDelete;    /* file name when SQLITE_OPEN_DELETEONCLOSE */
   int            iLock;      /* SQLite lock level */
   HB_FOFFSET     nShared;    /* our byte in shared range or 0 */
   HB_BOOL        fReserved;  /* we own RESERVED byte */
   HB_BOOL        fPending;   /* we own PENDING byte */
   HB_BOOL        fExclusive; /* we own the whole shared range */
   int            iSector;
   /* temporary files */
   sqlite3_int64  nSize;
   char **        pChunks;
   int            iChunks;
} HB_SQLVFS_FILE, * PHB_SQLVFS_FILE;

#define HB_SQLVFS_GET( p )    ( ( PHB_SQLVFS_FILE ) ( p ) )

static sqlite3_vfs * s_pBaseVfs = NULL;   /* native VFS */

/*
 * IO drivers can execute PRG code or generate RT errors, i.e. when connection
 * with server is lost. SQLite has to finish current operation and make
 * rollback also when BREAK or QUIT request is active.
 */

static HB_BOOL s_enter( void )
{
   /* it fails in threads without HVM stack and after HVM exit */
   return hb_vmRequestReenter();
}

/* returns HB_FALSE if IO operation was interrupted by BREAK or QUIT */
static HB_BOOL s_leave( void )
{
   HB_BOOL fResult = hb_vmRequestQuery() == 0;

   hb_vmRequestRestore();

   return fResult;
}

/* --- file names --- */

/*
 * SQLite always uses UTF-8 file names, also the ones taken from SQL code
 * (ATTACH), and hb_file*() functions expect names in HVM codepage.
 * These functions need active HVM stack: s_enter()
 */

/* returns item with file name or NULL if name cannot be used */
static PHB_ITEM s_nameFromUTF8( const char * pszName )
{
   PHB_ITEM pName = hb_itemPutStrUTF8( NULL, pszName );
   void * hName;

   /* Characters which do not exist in HVM codepage are replaced by
    * the same substitute so different files could have the same name.
    * Longer names are silently cut by Harbour file functions.
    */
   if( strcmp( hb_itemGetStrUTF8( pName, &hName, NULL ), pszName ) != 0 ||
       hb_itemGetCLen( pName ) >= HB_PATH_MAX )
   {
      hb_itemRelease( pName );
      pName = NULL;
   }
   hb_strfree( hName );

   return pName;
}

/* --- temporary files, they are accessed also by threads without HVM stack --- */

static void s_memResize( PHB_SQLVFS_FILE pFile, sqlite3_int64 nSize )
{
   int iChunks = ( int ) ( ( nSize + HB_SQLVFS_CHUNK - 1 ) / HB_SQLVFS_CHUNK );

   while( pFile->iChunks > iChunks )
      sqlite3_free( pFile->pChunks[ --pFile->iChunks ] );
   if( iChunks == 0 )
   {
      sqlite3_free( pFile->pChunks );
      pFile->pChunks = NULL;
   }
   else if( nSize < pFile->nSize )
   {
      int iPos = ( int ) ( nSize % HB_SQLVFS_CHUNK );

      if( iPos != 0 )
         memset( pFile->pChunks[ iChunks - 1 ] + iPos, 0, HB_SQLVFS_CHUNK - iPos );
   }
   if( nSize < pFile->nSize )
      pFile->nSize = nSize;
}

static int s_memClose( sqlite3_file * pSqlFile )
{
   s_memResize( HB_SQLVFS_GET( pSqlFile ), 0 );
   pSqlFile->pMethods = NULL;
   return SQLITE_OK;
}

static int s_memRead( sqlite3_file * pSqlFile, void * pBuffer, int iAmt, sqlite3_int64 nOffset )
{
   PHB_SQLVFS_FILE pFile = HB_SQLVFS_GET( pSqlFile );
   char * pDst = ( char * ) pBuffer;

   while( iAmt > 0 && nOffset < pFile->nSize )
   {
      int iPos = ( int ) ( nOffset % HB_SQLVFS_CHUNK ),
          iLen = HB_SQLVFS_CHUNK - iPos;

      if( iLen > iAmt )
         iLen = iAmt;
      if( iLen > pFile->nSize - nOffset )
         iLen = ( int ) ( pFile->nSize - nOffset );
      memcpy( pDst, pFile->pChunks[ ( int ) ( nOffset / HB_SQLVFS_CHUNK ) ] + iPos, iLen );
      pDst += iLen;
      nOffset += iLen;
      iAmt -= iLen;
   }
   if( iAmt > 0 )
   {
      memset( pDst, 0, iAmt );
      return SQLITE_IOERR_SHORT_READ;
   }
   return SQLITE_OK;
}

static int s_memWrite( sqlite3_file * pSqlFile, const void * pBuffer, int iAmt, sqlite3_int64 nOffset )
{
   PHB_SQLVFS_FILE pFile = HB_SQLVFS_GET( pSqlFile );
   const char * pSrc = ( const char * ) pBuffer;
   int iChunks = ( int ) ( ( nOffset + iAmt + HB_SQLVFS_CHUNK - 1 ) / HB_SQLVFS_CHUNK );

   if( iChunks > pFile->iChunks )
   {
      /* pointer table size is always rounded to 256 items */
      int iBlocks = ( iChunks + 255 ) / 256;

      if( pFile->pChunks == NULL || iBlocks != ( pFile->iChunks + 255 ) / 256 )
      {
         char ** pChunks = ( char ** ) sqlite3_realloc( pFile->pChunks,
                                                        iBlocks * 256 * ( int ) sizeof( char * ) );
         if( pChunks == NULL )
            return SQLITE_IOERR_NOMEM;
         pFile->pChunks = pChunks;
      }
      while( pFile->iChunks < iChunks )
      {
         char * pChunk = ( char * ) sqlite3_malloc( HB_SQLVFS_CHUNK );
         if( pChunk == NULL )
            return SQLITE_IOERR_NOMEM;
         memset( pChunk, 0, HB_SQLVFS_CHUNK );
         pFile->pChunks[ pFile->iChunks++ ] = pChunk;
      }
   }
   while( iAmt > 0 )
   {
      int iPos = ( int ) ( nOffset % HB_SQLVFS_CHUNK ),
          iLen = HB_SQLVFS_CHUNK - iPos;

      if( iLen > iAmt )
         iLen = iAmt;
      memcpy( pFile->pChunks[ ( int ) ( nOffset / HB_SQLVFS_CHUNK ) ] + iPos, pSrc, iLen );
      pSrc += iLen;
      nOffset += iLen;
      iAmt -= iLen;
   }
   if( nOffset > pFile->nSize )
      pFile->nSize = nOffset;
   return SQLITE_OK;
}

static int s_memTruncate( sqlite3_file * pSqlFile, sqlite3_int64 nSize )
{
   s_memResize( HB_SQLVFS_GET( pSqlFile ), nSize );
   return SQLITE_OK;
}

static int s_memSync( sqlite3_file * pSqlFile, int iFlags )
{
   HB_SYMBOL_UNUSED( pSqlFile );
   HB_SYMBOL_UNUSED( iFlags );
   return SQLITE_OK;
}

static int s_memSize( sqlite3_file * pSqlFile, sqlite3_int64 * pnSize )
{
   *pnSize = HB_SQLVFS_GET( pSqlFile )->nSize;
   return SQLITE_OK;
}

static int s_memLock( sqlite3_file * pSqlFile, int iLock )
{
   HB_SYMBOL_UNUSED( pSqlFile );
   HB_SYMBOL_UNUSED( iLock );
   return SQLITE_OK;
}

static int s_memCheckReserved( sqlite3_file * pSqlFile, int * piResult )
{
   HB_SYMBOL_UNUSED( pSqlFile );
   *piResult = 0;
   return SQLITE_OK;
}

static int s_memControl( sqlite3_file * pSqlFile, int iOp, void * pArg )
{
   HB_SYMBOL_UNUSED( pSqlFile );
   HB_SYMBOL_UNUSED( iOp );
   HB_SYMBOL_UNUSED( pArg );
   return SQLITE_NOTFOUND;
}

static int s_memSector( sqlite3_file * pSqlFile )
{
   HB_SYMBOL_UNUSED( pSqlFile );
   return HB_SQLVFS_SECTOR;
}

static int s_fileDevice( sqlite3_file * pSqlFile )
{
   HB_SYMBOL_UNUSED( pSqlFile );
   return 0;
}

static const sqlite3_io_methods s_memMethods =
{
   1,
   s_memClose,
   s_memRead,
   s_memWrite,
   s_memTruncate,
   s_memSync,
   s_memSize,
   s_memLock,
   s_memLock,
   s_memCheckReserved,
   s_memControl,
   s_memSector,
   s_fileDevice
#if SQLITE_VERSION_NUMBER >= 3007017
   , NULL, NULL, NULL, NULL, NULL, NULL
#else
   , NULL, NULL, NULL, NULL
#endif
};

/* --- locks --- */

static int s_lockSet( PHB_SQLVFS_FILE pFile, HB_FOFFSET nStart, HB_FOFFSET nLen, int iType )
{
   HB_ERRCODE errCode;

   hb_fsSetError( 0 );
   if( hb_fileLock( pFile->pFile, nStart, nLen, FL_LOCK | iType ) )
      return SQLITE_OK;
   errCode = hb_fsError();

   /* driver without locks or wrong handle, waiting cannot help */
   return errCode == HB_FILE_ERR_UNSUPPORTED || errCode == 6 ?
          SQLITE_IOERR_LOCK : SQLITE_BUSY;
}

static HB_BOOL s_lockFree( PHB_SQLVFS_FILE pFile, HB_FOFFSET nStart, HB_FOFFSET nLen )
{
   return hb_fileLock( pFile->pFile, nStart, nLen, FL_UNLOCK );
}

/*
 * Each reader locks one random byte from shared range. hb_fileLock() does not
 * accept overlapped locks from the same process, even the shared ones, so
 * locking the whole range would block other connections in the same process
 * or other clients of the same netio server. It's compatible with native
 * VFSes because writer always locks the whole range.
 */
static int s_lockShared( PHB_SQLVFS_FILE pFile )
{
   int iResult = SQLITE_BUSY, iTry;

   for( iTry = 0; iTry < HB_SQLVFS_RETRY && iResult == SQLITE_BUSY; ++iTry )
   {
      HB_UINT uiRandom = 0;
      HB_FOFFSET nOffset;

      s_pBaseVfs->xRandomness( s_pBaseVfs, sizeof( uiRandom ), ( char * ) &uiRandom );
      nOffset = HB_SQLVFS_SHARED + uiRandom % HB_SQLVFS_SHAREDSIZE;
      iResult = s_lockSet( pFile, nOffset, 1, FLX_SHARED );
      if( iResult == SQLITE_OK )
         pFile->nShared = nOffset;
   }

   return iResult;
}

/* only locks owned by this file can be removed, hb_fileLock()
 * does not check the owner inside the same process
 */
static HB_BOOL s_unlock( PHB_SQLVFS_FILE pFile, int iLock )
{
   HB_BOOL fResult = HB_TRUE;

   if( pFile->fExclusive )
   {
      if( ! s_lockFree( pFile, HB_SQLVFS_SHARED, HB_SQLVFS_SHAREDSIZE ) )
         fResult = HB_FALSE;
      pFile->fExclusive = HB_FALSE;
      /* new readers and writers are still blocked by PENDING byte */
      if( iLock == SQLITE_LOCK_SHARED && s_lockShared( pFile ) != SQLITE_OK )
         fResult = HB_FALSE;
   }
   if( iLock == SQLITE_LOCK_NONE && pFile->nShared )
   {
      if( ! s_lockFree( pFile, pFile->nShared, 1 ) )
         fResult = HB_FALSE;
      pFile->nShared = 0;
   }
   if( pFile->fReserved )
   {
      if( ! s_lockFree( pFile, HB_SQLVFS_RESERVED, 1 ) )
         fResult = HB_FALSE;
      pFile->fReserved = HB_FALSE;
   }
   if( pFile->fPending )
   {
      if( ! s_lockFree( pFile, HB_SQLVFS_PENDING, 1 ) )
         fResult = HB_FALSE;
      pFile->fPending = HB_FALSE;
   }
   pFile->iLock = iLock;

   return fResult;
}

static int s_fileLock( sqlite3_file * pSqlFile, int iLock )
{
   PHB_SQLVFS_FILE pFile = HB_SQLVFS_GET( pSqlFile );
   int iResult = SQLITE_OK, iTry;

   if( pFile->iLock >= iLock )
      return SQLITE_OK;
   if( ! s_enter() )
      return SQLITE_IOERR_LOCK;

   switch( iLock )
   {
      case SQLITE_LOCK_SHARED:
         /* PENDING byte is locked only for a while so other reader from
          * the same process can be the reason of conflict
          */
         for( iTry = 0;; )
         {
            iResult = s_lockSet( pFile, HB_SQLVFS_PENDING, 1, FLX_SHARED );
            if( iResult != SQLITE_BUSY || ++iTry >= HB_SQLVFS_RETRY )
               break;
            hb_vmUnlock();
            s_pBaseVfs->xSleep( s_pBaseVfs, 1000 );
            hb_vmLock();
         }
         if( iResult == SQLITE_OK )
         {
            iResult = s_lockShared( pFile );
            if( ! s_lockFree( pFile, HB_SQLVFS_PENDING, 1 ) && iResult == SQLITE_OK )
               iResult = SQLITE_IOERR_UNLOCK;
         }
         break;

      case SQLITE_LOCK_RESERVED:
         iResult = s_lockSet( pFile, HB_SQLVFS_RESERVED, 1, FLX_EXCLUSIVE );
         if( iResult == SQLITE_OK )
            pFile->fReserved = HB_TRUE;
         break;

      case SQLITE_LOCK_EXCLUSIVE:
         if( ! pFile->fPending )
         {
            iResult = s_lockSet( pFile, HB_SQLVFS_PENDING, 1, FLX_EXCLUSIVE );
            if( iResult == SQLITE_OK )
            {
               pFile->fPending = HB_TRUE;
               pFile->iLock = SQLITE_LOCK_PENDING;
            }
         }
         if( iResult == SQLITE_OK )
         {
            /* PENDING lock blocks other writers so it's safe */
            if( pFile->nShared )
            {
               s_lockFree( pFile, pFile->nShared, 1 );
               pFile->nShared = 0;
            }
            iResult = s_lockSet( pFile, HB_SQLVFS_SHARED, HB_SQLVFS_SHAREDSIZE, FLX_EXCLUSIVE );
            if( iResult == SQLITE_OK )
               pFile->fExclusive = HB_TRUE;
            else if( s_lockShared( pFile ) != SQLITE_OK )
               iResult = SQLITE_IOERR_RDLOCK;
         }
         break;
   }

   if( ! s_leave() )
      iResult = SQLITE_IOERR_LOCK;
   if( iResult == SQLITE_OK )
      pFile->iLock = iLock;

   return iResult;
}

static int s_fileUnlock( sqlite3_file * pSqlFile, int iLock )
{
   PHB_SQLVFS_FILE pFile = HB_SQLVFS_GET( pSqlFile );
   HB_BOOL fResult;

   if( pFile->iLock <= iLock )
      return SQLITE_OK;
   if( ! s_enter() )
      return SQLITE_IOERR_UNLOCK;
   fResult = s_unlock( pFile, iLock );
   if( ! s_leave() )
      fResult = HB_FALSE;

   return fResult ? SQLITE_OK : SQLITE_IOERR_UNLOCK;
}

static int s_fileCheckReserved( sqlite3_file * pSqlFile, int * piResult )
{
   PHB_SQLVFS_FILE pFile = HB_SQLVFS_GET( pSqlFile );
   int iTest;

   *piResult = 0;
   if( pFile->iLock >= SQLITE_LOCK_RESERVED )
   {
      *piResult = 1;
      return SQLITE_OK;
   }
   if( ! s_enter() )
      return SQLITE_IOERR_CHECKRESERVEDLOCK;
   iTest = hb_fileLockTest( pFile->pFile, HB_SQLVFS_RESERVED, 1, FLX_EXCLUSIVE );
   /* wrong answer can hide hot journal so errors have to be reported */
   if( ! s_leave() || iTest < 0 )
      return SQLITE_IOERR_CHECKRESERVEDLOCK;
   *piResult = iTest != 0;

   return SQLITE_OK;
}

/* --- file methods --- */

static int s_fileClose( sqlite3_file * pSqlFile )
{
   PHB_SQLVFS_FILE pFile = HB_SQLVFS_GET( pSqlFile );

   if( s_enter() )
   {
      /* hb_fileClose() leaves locks active if the same file is still
       * open by other connection
       */
      s_unlock( pFile, SQLITE_LOCK_NONE );
      hb_fileClose( pFile->pFile );
      if( pFile->pDelete )
      {
         hb_fileDelete( hb_itemGetCPtr( pFile->pDelete ) );
         hb_itemRelease( pFile->pDelete );
      }
      s_leave();
   }
   pFile->pDelete = NULL;
   pFile->pFile = NULL;
   pSqlFile->pMethods = NULL;

   return SQLITE_OK;
}

static int s_fileRead( sqlite3_file * pSqlFile, void * pBuffer, int iAmt, sqlite3_int64 nOffset )
{
   PHB_SQLVFS_FILE pFile = HB_SQLVFS_GET( pSqlFile );
   int iDone = 0, iResult = SQLITE_OK;

   if( ! s_enter() )
      return SQLITE_IOERR_READ;

   while( iDone < iAmt )
   {
      HB_SIZE nRead;

      hb_fsSetError( 0 );
      nRead = hb_fileReadAt( pFile->pFile, ( char * ) pBuffer + iDone,
                             ( HB_SIZE ) ( iAmt - iDone ), nOffset + iDone );
      if( nRead == 0 || nRead > ( HB_SIZE ) ( iAmt - iDone ) )
      {
         HB_ERRCODE errCode = hb_fsError();

         iResult = SQLITE_IOERR_READ;
         if( nRead == 0 && ( errCode == 0 || errCode == HB_SQLVFS_ERR_EOF ) )
         {
            HB_FOFFSET nSize;

            /* not all drivers report errors, verify that it's real EOF */
            hb_fsSetError( 0 );
            nSize = hb_fileSize( pFile->pFile );
            if( hb_fsError() == 0 && nSize <= nOffset + iDone )
               iResult = SQLITE_IOERR_SHORT_READ;
         }
         break;
      }
      iDone += ( int ) nRead;
   }

   if( ! s_leave() )
      iResult = SQLITE_IOERR_READ;
   if( iResult == SQLITE_IOERR_SHORT_READ )
      memset( ( char * ) pBuffer + iDone, 0, iAmt - iDone );

   return iResult;
}

static int s_fileWrite( sqlite3_file * pSqlFile, const void * pBuffer, int iAmt, sqlite3_int64 nOffset )
{
   PHB_SQLVFS_FILE pFile = HB_SQLVFS_GET( pSqlFile );
   int iDone = 0, iResult = SQLITE_OK;

   if( ! s_enter() )
      return SQLITE_IOERR_WRITE;

   while( iDone < iAmt )
   {
      HB_SIZE nWritten;

      hb_fsSetError( 0 );
      nWritten = hb_fileWriteAt( pFile->pFile, ( const char * ) pBuffer + iDone,
                                 ( HB_SIZE ) ( iAmt - iDone ), nOffset + iDone );
      if( nWritten == 0 || nWritten > ( HB_SIZE ) ( iAmt - iDone ) )
      {
         HB_ERRCODE errCode = hb_fsError();
         /* 29: ENOSPC in *nixes, 39 and 112: disk full in MS-Windows */
         iResult = errCode == 29 || errCode == 39 || errCode == 112 ?
                   SQLITE_FULL : SQLITE_IOERR_WRITE;
         break;
      }
      iDone += ( int ) nWritten;
   }

   return s_leave() ? iResult : SQLITE_IOERR_WRITE;
}

static int s_fileTruncate( sqlite3_file * pSqlFile, sqlite3_int64 nSize )
{
   HB_BOOL fResult;

   if( ! s_enter() )
      return SQLITE_IOERR_TRUNCATE;
   fResult = hb_fileTruncAt( HB_SQLVFS_GET( pSqlFile )->pFile, nSize );

   return s_leave() && fResult ? SQLITE_OK : SQLITE_IOERR_TRUNCATE;
}

static int s_fileSync( sqlite3_file * pSqlFile, int iFlags )
{
   HB_BOOL fResult;

   HB_SYMBOL_UNUSED( iFlags );

   if( ! s_enter() )
      return SQLITE_IOERR_FSYNC;
   hb_fsSetError( 0 );
   hb_fileCommit( HB_SQLVFS_GET( pSqlFile )->pFile );
   fResult = hb_fsError() == 0;

   return s_leave() && fResult ? SQLITE_OK : SQLITE_IOERR_FSYNC;
}

static int s_fileSize( sqlite3_file * pSqlFile, sqlite3_int64 * pnSize )
{
   HB_BOOL fResult;

   if( ! s_enter() )
      return SQLITE_IOERR_FSTAT;
   hb_fsSetError( 0 );
   *pnSize = hb_fileSize( HB_SQLVFS_GET( pSqlFile )->pFile );
   fResult = hb_fsError() == 0;

   return s_leave() && fResult ? SQLITE_OK : SQLITE_IOERR_FSTAT;
}

static int s_fileControl( sqlite3_file * pSqlFile, int iOp, void * pArg )
{
   switch( iOp )
   {
      case SQLITE_FCNTL_LOCKSTATE:
         *( int * ) pArg = HB_SQLVFS_GET( pSqlFile )->iLock;
         return SQLITE_OK;
#if defined( SQLITE_FCNTL_VFSNAME )
      case SQLITE_FCNTL_VFSNAME:
         *( char ** ) pArg = sqlite3_mprintf( "%s", HB_SQLVFS_NAME );
         return SQLITE_OK;
#endif
   }
   return SQLITE_NOTFOUND;
}

static int s_fileSector( sqlite3_file * pSqlFile )
{
   return HB_SQLVFS_GET( pSqlFile )->iSector;
}

static const sqlite3_io_methods s_fileMethods =
{
   1,
   s_fileClose,
   s_fileRead,
   s_fileWrite,
   s_fileTruncate,
   s_fileSync,
   s_fileSize,
   s_fileLock,
   s_fileUnlock,
   s_fileCheckReserved,
   s_fileControl,
   s_fileSector,
   s_fileDevice
#if SQLITE_VERSION_NUMBER >= 3007017
   , NULL, NULL, NULL, NULL, NULL, NULL
#else
   , NULL, NULL, NULL, NULL
#endif
};

/* --- VFS methods --- */

static int s_vfsOpen( sqlite3_vfs * pVfs, const char * pszName,
                      sqlite3_file * pSqlFile, int iFlags, int * piOutFlags )
{
   PHB_SQLVFS_FILE pFile = HB_SQLVFS_GET( pSqlFile );
   HB_FATTR nExFlags = FO_DENYNONE | FO_PRIVATE;
   PHB_ITEM pName;

   HB_SYMBOL_UNUSED( pVfs );

   memset( pFile, 0, sizeof( *pFile ) );

   if( pszName == NULL )
   {
      pSqlFile->pMethods = &s_memMethods;
      if( piOutFlags )
         *piOutFlags = iFlags;
      return SQLITE_OK;
   }

   if( iFlags & SQLITE_OPEN_READWRITE )
   {
      nExFlags |= FO_READWRITE;
      if( iFlags & SQLITE_OPEN_CREATE )
         nExFlags |= ( iFlags & SQLITE_OPEN_EXCLUSIVE ) ? FXO_UNIQUE : FXO_APPEND;
   }
   else
      nExFlags |= FO_READ;

   pFile->iSector = HB_SQLVFS_SECTOR;
   if( iFlags & ( SQLITE_OPEN_MAIN_DB | SQLITE_OPEN_MAIN_JOURNAL | SQLITE_OPEN_WAL ) )
   {
      sqlite3_int64 nSector = sqlite3_uri_int64( pszName, "sector", HB_SQLVFS_SECTOR );

      if( nSector < 512 || nSector > HB_SQLVFS_SECTORMAX || ( nSector & ( nSector - 1 ) ) != 0 )
         return SQLITE_MISUSE;
      pFile->iSector = ( int ) nSector;
   }

   if( ! s_enter() )
      return SQLITE_CANTOPEN;

   pName = s_nameFromUTF8( pszName );
   if( pName )
   {
      pFile->pFile = hb_fileExtOpen( hb_itemGetCPtr( pName ), NULL, nExFlags, NULL, NULL );
      if( pFile->pFile == NULL && hb_vmRequestQuery() == 0 &&
          ( iFlags & SQLITE_OPEN_MAIN_DB ) && ( iFlags & SQLITE_OPEN_READWRITE ) )
      {
         /* like in native VFSes, use read only mode if write is forbidden */
         pFile->pFile = hb_fileExtOpen( hb_itemGetCPtr( pName ), NULL,
                                        FO_READ | FO_DENYNONE | FO_PRIVATE, NULL, NULL );
         if( pFile->pFile )
            iFlags = ( iFlags & ~( SQLITE_OPEN_READWRITE | SQLITE_OPEN_CREATE ) ) |
                     SQLITE_OPEN_READONLY;
      }
      if( pFile->pFile && ( iFlags & SQLITE_OPEN_DELETEONCLOSE ) )
         pFile->pDelete = pName;
      else
         hb_itemRelease( pName );
   }

   if( ! s_leave() && pFile->pFile )
   {
      pSqlFile->pMethods = &s_fileMethods;
      s_fileClose( pSqlFile );
   }

   if( pFile->pFile == NULL )
      return SQLITE_CANTOPEN;

   pSqlFile->pMethods = &s_fileMethods;
   if( piOutFlags )
      *piOutFlags = iFlags;

   return SQLITE_OK;
}

static int s_vfsExists( const char * pszName, int * piResult )
{
   HB_BOOL fExists = HB_FALSE;
   PHB_ITEM pName;

   if( ! s_enter() )
      return SQLITE_IOERR_ACCESS;
   pName = s_nameFromUTF8( pszName );
   if( pName )
   {
      fExists = hb_fileExists( hb_itemGetCPtr( pName ), NULL );
      hb_itemRelease( pName );
   }
   if( ! s_leave() )
      return SQLITE_IOERR_ACCESS;
   *piResult = fExists ? 1 : 0;

   return SQLITE_OK;
}

static int s_vfsDelete( sqlite3_vfs * pVfs, const char * pszName, int iSyncDir )
{
   HB_BOOL fResult = HB_FALSE;
   PHB_ITEM pName;
   int iExists = 0;

   HB_SYMBOL_UNUSED( pVfs );
   HB_SYMBOL_UNUSED( iSyncDir );  /* no such functionality in FILE IO API */

   if( ! s_enter() )
      return SQLITE_IOERR_DELETE;
   pName = s_nameFromUTF8( pszName );
   if( pName )
   {
      fResult = hb_fileDelete( hb_itemGetCPtr( pName ) );
      hb_itemRelease( pName );
   }
   if( ! s_leave() )
      return SQLITE_IOERR_DELETE;
   if( fResult )
      return SQLITE_OK;
#if defined( SQLITE_IOERR_DELETE_NOENT )
   if( s_vfsExists( pszName, &iExists ) == SQLITE_OK && ! iExists )
      return SQLITE_IOERR_DELETE_NOENT;
#endif
   return SQLITE_IOERR_DELETE;
}

static int s_vfsAccess( sqlite3_vfs * pVfs, const char * pszName, int iFlags, int * piResult )
{
   HB_SYMBOL_UNUSED( pVfs );
   HB_SYMBOL_UNUSED( iFlags );

   *piResult = 0;
   return s_vfsExists( pszName, piResult );
}

static int s_vfsFullPathname( sqlite3_vfs * pVfs, const char * pszName, int iSize, char * pszOut )
{
   int iResult = SQLITE_CANTOPEN;
   PHB_ITEM pName;

   HB_SYMBOL_UNUSED( pVfs );

   if( ! s_enter() )
      return SQLITE_CANTOPEN;

   pName = s_nameFromUTF8( pszName );
   if( pName )
   {
      if( ! hb_fileIsLocalName( hb_itemGetCPtr( pName ) ) )
      {
         /* the format of names used by IO drivers is unknown so such
          * names cannot be changed, they should contain absolute path
          */
         if( strlen( pszName ) < ( size_t ) iSize )
         {
            hb_strncpy( pszOut, pszName, iSize - 1 );
            iResult = SQLITE_OK;
         }
      }
      else
      {
#if defined( HB_OS_UNIX )
         /* native VFS checks symbolic links so it needs real name of
          * the file, hb_fsNameConv() converts it to OS codepage
          */
         char * pszFree = NULL;
         const char * pszOS = hb_osEncodeCP( hb_itemGetCPtr( pName ), &pszFree, NULL );

         iResult = s_pBaseVfs->xFullPathname( s_pBaseVfs, pszOS, iSize, pszOut );
         if( pszFree )
            hb_xfree( pszFree );
         /* SQLITE_OK_SYMLINK is also possible */
         if( ( iResult & 0xFF ) == SQLITE_OK )
         {
            const char * pszUTF8;
            void * hName;
            HB_SIZE nLen;

            pszFree = NULL;
            hb_itemPutC( pName, hb_osDecodeCP( pszOut, &pszFree, NULL ) );
            if( pszFree )
               hb_xfree( pszFree );
            pszUTF8 = hb_itemGetStrUTF8( pName, &hName, &nLen );
            if( nLen < ( HB_SIZE ) iSize )
               hb_strncpy( pszOut, pszUTF8, iSize - 1 );
            else
               iResult = SQLITE_CANTOPEN;
            hb_strfree( hName );
         }
#else
         iResult = s_pBaseVfs->xFullPathname( s_pBaseVfs, pszName, iSize, pszOut );
#endif
      }
      hb_itemRelease( pName );
   }

   return s_leave() ? iResult : SQLITE_CANTOPEN;
}

static void * s_vfsDlOpen( sqlite3_vfs * pVfs, const char * pszName )
{
   HB_SYMBOL_UNUSED( pVfs );
   return s_pBaseVfs->xDlOpen ? s_pBaseVfs->xDlOpen( s_pBaseVfs, pszName ) : NULL;
}

static void s_vfsDlError( sqlite3_vfs * pVfs, int iSize, char * pszError )
{
   HB_SYMBOL_UNUSED( pVfs );
   if( s_pBaseVfs->xDlError )
      s_pBaseVfs->xDlError( s_pBaseVfs, iSize, pszError );
   else if( iSize > 0 )
      *pszError = '\0';
}

static void( *s_vfsDlSym( sqlite3_vfs * pVfs, void * pHandle, const char * pszSymbol ) )( void )
{
   HB_SYMBOL_UNUSED( pVfs );
   return s_pBaseVfs->xDlSym ? s_pBaseVfs->xDlSym( s_pBaseVfs, pHandle, pszSymbol ) : NULL;
}

static void s_vfsDlClose( sqlite3_vfs * pVfs, void * pHandle )
{
   HB_SYMBOL_UNUSED( pVfs );
   if( s_pBaseVfs->xDlClose )
      s_pBaseVfs->xDlClose( s_pBaseVfs, pHandle );
}

static int s_vfsRandomness( sqlite3_vfs * pVfs, int iSize, char * pBuffer )
{
   HB_SYMBOL_UNUSED( pVfs );
   return s_pBaseVfs->xRandomness( s_pBaseVfs, iSize, pBuffer );
}

static int s_vfsSleep( sqlite3_vfs * pVfs, int iMicroSec )
{
   int iResult;

   HB_SYMBOL_UNUSED( pVfs );
   hb_vmUnlock();
   iResult = s_pBaseVfs->xSleep( s_pBaseVfs, iMicroSec );
   hb_vmLock();
   return iResult;
}

static int s_vfsCurrentTime( sqlite3_vfs * pVfs, double * pdTime )
{
   HB_SYMBOL_UNUSED( pVfs );
   if( s_pBaseVfs->xCurrentTime )
      return s_pBaseVfs->xCurrentTime( s_pBaseVfs, pdTime );
   else
   {
      sqlite3_int64 nTime = 0;
      int iResult = s_pBaseVfs->xCurrentTimeInt64( s_pBaseVfs, &nTime );
      *pdTime = nTime / 86400000.0;
      return iResult;
   }
}

static int s_vfsCurrentTimeInt64( sqlite3_vfs * pVfs, sqlite3_int64 * pnTime )
{
   HB_SYMBOL_UNUSED( pVfs );
   return s_pBaseVfs->xCurrentTimeInt64( s_pBaseVfs, pnTime );
}

static int s_vfsGetLastError( sqlite3_vfs * pVfs, int iSize, char * pszError )
{
   HB_SYMBOL_UNUSED( pVfs );
   HB_SYMBOL_UNUSED( iSize );
   HB_SYMBOL_UNUSED( pszError );
   return 0;
}

static sqlite3_vfs s_vfs;

static int hb_sqlite3_vfsRegister( HB_BOOL fDefault )
{
   if( s_pBaseVfs == NULL )
   {
      sqlite3_vfs * pBaseVfs = sqlite3_vfs_find( NULL );

      if( pBaseVfs == NULL )
         return SQLITE_ERROR;

      s_vfs.iVersion      = pBaseVfs->iVersion >= 2 && pBaseVfs->xCurrentTimeInt64 ? 2 : 1;
      s_vfs.szOsFile      = sizeof( HB_SQLVFS_FILE );
      s_vfs.mxPathname    = HB_PATH_MAX - 1;
      s_vfs.zName         = HB_SQLVFS_NAME;
      s_vfs.xOpen         = s_vfsOpen;
      s_vfs.xDelete       = s_vfsDelete;
      s_vfs.xAccess       = s_vfsAccess;
      s_vfs.xFullPathname = s_vfsFullPathname;
      s_vfs.xDlOpen       = s_vfsDlOpen;
      s_vfs.xDlError      = s_vfsDlError;
      s_vfs.xDlSym        = s_vfsDlSym;
      s_vfs.xDlClose      = s_vfsDlClose;
      s_vfs.xRandomness   = s_vfsRandomness;
      s_vfs.xSleep        = s_vfsSleep;
      s_vfs.xCurrentTime  = s_vfsCurrentTime;
      s_vfs.xGetLastError = s_vfsGetLastError;
      if( s_vfs.iVersion >= 2 )
         s_vfs.xCurrentTimeInt64 = s_vfsCurrentTimeInt64;

      s_pBaseVfs = pBaseVfs;
   }

   return sqlite3_vfs_register( &s_vfs, fDefault );
}

#endif /* SQLITE_VERSION_NUMBER >= 3007000 */

/* checks if sqlite3_open_v2() with given parameters uses our VFS */
HB_BOOL hb_sqlite3_vfsIsHarbour( const char * pszName, int iFlags, const char * pszVfs )
{
#if SQLITE_VERSION_NUMBER >= 3007000
   if( s_pBaseVfs )
   {
      if( ( iFlags & SQLITE_OPEN_URI ) && strncmp( pszName, "file:", 5 ) == 0 )
      {
         const char * pszParam = strchr( pszName, '?' );

         while( pszParam && *pszParam != '#' )
         {
            ++pszParam;
            if( strncmp( pszParam, "vfs=", 4 ) == 0 )
            {
               size_t nLen = strlen( HB_SQLVFS_NAME );

               pszParam += 4;
               return strncmp( pszParam, HB_SQLVFS_NAME, nLen ) == 0 &&
                      ( pszParam[ nLen ] == '\0' || pszParam[ nLen ] == '&' ||
                        pszParam[ nLen ] == '#' );
            }
            pszParam = strpbrk( pszParam, "&#" );
         }
      }
      return sqlite3_vfs_find( pszVfs ) == &s_vfs;
   }
#else
   HB_SYMBOL_UNUSED( pszName );
   HB_SYMBOL_UNUSED( iFlags );
   HB_SYMBOL_UNUSED( pszVfs );
#endif
   return HB_FALSE;
}

/**
   Register VFS "harbour" which uses Harbour FILE IO API

   hb_sqlite3_vfs_register( [<lDefault>] ) --> nResultCode

   <lDefault> is .T. if it should be used for all new connections
 */

HB_FUNC( HB_SQLITE3_VFS_REGISTER )
{
#if SQLITE_VERSION_NUMBER >= 3007000
   hb_retni( hb_sqlite3_vfsRegister( hb_parl( 1 ) ) );
#else
   hb_retni( -1 );
#endif
}
