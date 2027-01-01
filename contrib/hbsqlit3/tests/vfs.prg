/* Tests of SQLite VFS "harbour" */
#require "hbsqlit3"
#require "hbxorio"

#include "hbiousr.ch"
#include "fileio.ch"
#include "hbsqlit3.ch"

REQUEST HB_XORIO

#define RW  hb_bitOr( SQLITE_OPEN_READWRITE, SQLITE_OPEN_CREATE )

STATIC s_nFail := 0, s_cDir
STATIC s_aKey

PROCEDURE Main( cMode, cFile, cVfs, nArg )

   LOCAL c, i

   PosIO_Register( "pos:", .T. ) ; PosIO_Register( "nol:", .F. )
   hb_sqlite3_vfs_register()

   DO CASE
      CASE cMode == NIL
      CASE cMode == "count" ; Counter( cFile, cVfs, Val( nArg ) ) ; RETURN
      CASE cMode == "money" ; Money( cFile, cVfs ) ; RETURN
      CASE cMode == "work"  ; ? Work( cFile, 4096 ) ; RETURN
      CASE cMode == "exit"  ; Exec( Db( cFile ), "BEGIN; CREATE TABLE z(a)" ) ; RETURN   // exit with open transaction
      CASE cMode == "sum"   ; c := Db( cFile, cVfs ) ; ? One( c, "SELECT count(*)||':'||sum(v) FROM a" ), One( c, "PRAGMA integrity_check" ) ; RETURN
   ENDCASE

   s_cDir := hb_DirSepAdd( hb_DirTemp() ) + "vfst" + hb_ps() ; hb_DirBuild( s_cDir ) ; AEval( Directory( s_cDir + "*" ), {| a | FErase( s_cDir + a[ 1 ] ) } )

   ? "-- content identical to native SQLite, all page sizes"
   FOR EACH i IN { 512, 1024, 4096, 8192, 32768, 65536 }
      c := Work( s_cDir + "n" + hb_ntos( i ), i, "" )
      T( "plain  " + Str( i, 5 ), Work( s_cDir + "p" + hb_ntos( i ), i ) == c )
      T( "xor:   " + Str( i, 5 ), Work( "xor:" + s_cDir + "x" + hb_ntos( i ), i ) == c )
      T( "xor0:  " + Str( i, 5 ), Work( "xor0:" + s_cDir + "z" + hb_ntos( i ), i ) == c )
      T( "pos:   " + Str( i, 5 ), Work( "pos:" + s_cDir + "o" + hb_ntos( i ), i ) == c )
   NEXT

   T( "pos: over xor: (stacked)", Work( "pos:xor:" + s_cDir + "stk", 4096 ) == Work( s_cDir + "stn", 4096, "" ) )
   ? "-- files on disk"
   c := hb_MemoRead( s_cDir + "x4096" )
   T( "xor file has no readable text", ! "SECRETMARK" $ c .AND. ! "SQLite" $ c )
   hb_MemoWrit( s_cDir + "dec", hb_strXor( c, 42 ) )
   T( "decoded file is valid native db", One( Db( s_cDir + "dec", "" ), "PRAGMA integrity_check" ) == "ok" )
   hb_MemoRead( s_cDir + "o4096" )
   T( "pos file has no readable text", ! "SECRETMARK" $ c .AND. ! "SQLite" $ c )
   T( "PRG driver reads xor0: db", One( Db( "pos:" + s_cDir + "z4096" ), "PRAGMA integrity_check" ) == "ok" )
   T( "no journals left", Empty( Directory( s_cDir + "*-journal" ) ) )
   Locks( "" ) ; Locks( "xor:" ) ; Locks( "pos:" ) ; Locks( "xor0:" )
   ? "-- open modes"
   T( "missing file without CREATE refused", Empty( sqlite3_open_v2( "xor:" + s_cDir + "none", SQLITE_OPEN_READWRITE, "harbour" ) ) )
   T( "URI open", One( sqlite3_open_v2( "file:xor:" + s_cDir + "x4096?vfs=harbour&sector=8192", hb_bitOr( RW, SQLITE_OPEN_URI ) ), "SELECT count(*) FROM t" ) != NIL )
   T( "wrong sector refused", Empty( sqlite3_open_v2( "file:xor:" + s_cDir + "x4096?vfs=harbour&sector=777", hb_bitOr( RW, SQLITE_OPEN_URI ) ) ) )
   c := sqlite3_open_v2( "xor:" + s_cDir + "x4096", SQLITE_OPEN_READONLY, "harbour" )
   T( "read only reads", One( c, "SELECT count(*) FROM t" ) != NIL )
   T( "read only refuses writes", sqlite3_exec( c, "DELETE FROM t" ) != SQLITE_OK )
   T( "too long name refused", Empty( Db( "xor:" + s_cDir + Replicate( "a", 125 ) + "/" + Replicate( "b", 125 ) ) ) )
   T( "no old file for the next test", ! hb_vfExists( s_cDir + "nol" ) )
   c := hb_vfOpen( "nol:" + s_cDir + "nol", FO_CREAT + FO_READWRITE )
   T( "nol: driver refuses locks", ! Empty( c ) .AND. ! hb_vfLock( c, 0, 1 ) )
   c := Db( "nol:" + s_cDir + "nol" )
   i := sqlite3_exec( c, "CREATE TABLE t(a)" )
   T( "driver without locks refused, rc=" + hb_ntos( i := sqlite3_exec( c, "CREATE TABLE t(a)" ) ), i == SQLITE_IOERR )
   c := Db( "xor:" + s_cDir + "wal" )
   T( "WAL request falls back: " + One( c, "PRAGMA journal_mode=WAL" ), One( c, "PRAGMA journal_mode" ) == "delete" )
   T( "ATTACH uses the same VFS", sqlite3_exec( c, "ATTACH 'pos:" + s_cDir + "att' AS b; CREATE TABLE b.q(a); INSERT INTO b.q VALUES('SECRETMARK')" ) == 0 .AND. ;
      ! "SECRETMARK" $ hb_MemoRead( s_cDir + "att" ) .AND. ! Empty( hb_MemoRead( s_cDir + "att" ) ) )
   Threads( "xor:" ) ; Threads( "pos:" )
   ? ; ? iif( s_nFail == 0, "ALL PASSED", hb_ntos( s_nFail ) + " FAILED" ) ; ?

   ErrorLevel( s_nFail )

   RETURN
STATIC PROCEDURE T( c, l )
   ? iif( l, "  ok   ", "  FAIL " ) + c
   IF ! l ; s_nFail++ ; ENDIF
   RETURN

STATIC FUNCTION Db( cFile, cVfs )
   hb_default( @cVfs, "harbour" )
   RETURN sqlite3_open_v2( cFile, RW, iif( Empty( cVfs ), NIL, cVfs ) )

STATIC FUNCTION Exec( db, c )
   LOCAL n := sqlite3_exec( db, c )
   IF n != 0 ; ? "   exec", n, sqlite3_errmsg( db ), Left( c, 60 ) ; ENDIF
   RETURN n

STATIC FUNCTION One( db, c )
   LOCAL s := sqlite3_prepare( db, c ), x
   IF ! Empty( s )
      IF sqlite3_step( s ) == SQLITE_ROW ; x := sqlite3_column_text( s, 1 ) ; ENDIF
      sqlite3_finalize( s )
   ENDIF
   RETURN x

STATIC FUNCTION Work( cFile, nPage, cVfs )

   LOCAL db := Db( cFile, cVfs ), c, s, x := "", i

   Exec( db, "PRAGMA page_size=" + hb_ntos( nPage ) + "; PRAGMA cache_size=20; PRAGMA synchronous=OFF" )
   Exec( db, "CREATE TABLE t(id INTEGER PRIMARY KEY, a TEXT UNIQUE, b TEXT)" )
   Exec( db, "WITH RECURSIVE c(x) AS(SELECT 1 UNION ALL SELECT x+1 FROM c WHERE x<3000) INSERT INTO t SELECT x,'SECRETMARK'||(x*7919%100003),printf('%0*d',x%300,x) FROM c" )
   Exec( db, "INSERT INTO t VALUES(900000,'big',printf('%.*c',300000,'z'))" )
   Exec( db, "CREATE INDEX i ON t(b,a); DELETE FROM t WHERE id%3=0" )
   Exec( db, "BEGIN; UPDATE t SET b=b||'x'; DELETE FROM t WHERE id%2; ROLLBACK" )
   sqlite3_exec( db, "UPDATE t SET a='dup' WHERE id<2000" )       // fails, statement rollback
   Exec( db, "SAVEPOINT s; UPDATE t SET b='y'; ROLLBACK TO s; RELEASE s" )
   Exec( db, "CREATE TEMP TABLE tt AS SELECT * FROM t ORDER BY a||b; VACUUM" )

   FOR EACH c IN { "PRAGMA integrity_check", "PRAGMA page_size", "SELECT count(*)||sum(length(b)) FROM t", "SELECT count(*) FROM tt" }
      x += One( db, c ) + "|"
   NEXT

   s := sqlite3_prepare( db, "SELECT id||a||b FROM t ORDER BY b,a" ) ; c := "" ; i := 0

   DO WHILE sqlite3_step( s ) == SQLITE_ROW ; c := hb_MD5( c + sqlite3_column_text( s, 1 ) ) ; i++ ; ENDDO

   sqlite3_finalize( s )

   IF ! Left( x, 3 ) == "ok|" .OR. i < 1000 ; ? "   bad:", Left( x, 100 ), i ; RETURN "bad" + cFile ; ENDIF

   RETURN x + c

STATIC PROCEDURE Locks( cPref )

   LOCAL a, b, n, f := cPref + s_cDir + "lk" + StrTran( cPref, ":" )

   ? "-- two connections in one process", cPref
   a := Db( f ) ; b := Db( f )
   Exec( a, "CREATE TABLE t(a); INSERT INTO t VALUES(1)" )
   T( "two readers together", Exec( a, "BEGIN; SELECT * FROM t" ) + Exec( b, "BEGIN; SELECT * FROM t" ) == 0 )
   T( "write blocked by reader at commit", sqlite3_exec( a, "INSERT INTO t VALUES(2); COMMIT" ) == SQLITE_BUSY )
   T( "second writer blocked", sqlite3_exec( b, "INSERT INTO t VALUES(3)" ) == SQLITE_BUSY )
   sqlite3_exec( b, "ROLLBACK" )
   T( "commit works after reader ends", ( n := sqlite3_exec( a, "COMMIT" ) ) == 0 )
   IF n != 0 ; ? n, sqlite3_errmsg( a ) ; ENDIF
   T( "other connection sees it", One( b, "SELECT count(*) FROM t" ) == "2" )
   Exec( a, "BEGIN EXCLUSIVE" )
   T( "exclusive blocks reader", One( b, "SELECT count(*) FROM t" ) == NIL )
   a := NIL ; hb_gcAll( .T. )
   T( "closing connection frees its locks", One( b, "SELECT count(*) FROM t" ) == "2" .AND. sqlite3_exec( b, "INSERT INTO t VALUES(4)" ) == 0 )

   RETURN

STATIC PROCEDURE Threads( cPref )

   LOCAL a := {}, i, f := cPref + s_cDir + "th" + Left( cPref, 3 )

   ? "-- threads", cPref
   Exec( Db( f ), "CREATE TABLE c(n); INSERT INTO c VALUES(0)" )
   FOR i := 1 TO 6 ; AAdd( a, hb_threadStart( {|| Counter( f, "harbour", 50 ) } ) ) ; NEXT
   AEval( a, {| t | hb_threadJoin( t ) } )
   T( "6 threads x 50 increments: " + One( Db( f ), "SELECT n FROM c" ), One( Db( f ), "SELECT n FROM c" ) == "300" )
   RETURN

STATIC PROCEDURE Counter( f, cVfs, n )

   LOCAL db := Db( f, cVfs ), i, r, v

   sqlite3_busy_timeout( db, 60000 ) ; sqlite3_exec( db, "PRAGMA synchronous=OFF" )

   FOR i := 1 TO n
      IF ( r := sqlite3_exec( db, "BEGIN IMMEDIATE" ) ) == 0
         v := One( db, "SELECT n FROM c" )
         r := sqlite3_exec( db, "UPDATE c SET n=" + v + "+1; COMMIT" )
      ENDIF
      IF r != 0 ; ? "counter error", r, sqlite3_errmsg( db ) ; ENDIF
   NEXT

   RETURN

STATIC PROCEDURE Money( f, cVfs )

   LOCAL db := Db( f, cVfs ), i, x, y

   sqlite3_busy_timeout( db, 60000 ) ; Exec( db, "PRAGMA cache_size=5" )

   DO WHILE .T.
      Exec( db, "BEGIN IMMEDIATE" )
      FOR i := 1 TO 40
         x := hb_ntos( hb_RandomInt( 1, 2000 ) ) ; y := hb_ntos( hb_RandomInt( 1, 2000 ) )
         Exec( db, "UPDATE a SET v=v-5,p=hex(randomblob(200)) WHERE id=" + x + "; UPDATE a SET v=v+5 WHERE id=" + y )
      NEXT
      Exec( db, "COMMIT" )
   ENDDO

   RETURN

/* Test IO driver in pure PRG code: "pos:" prefix, XOR key depends on file position,
 * so wrong offsets are always visible.  It's only a test, not real protection. */

PROCEDURE PosIO_Register( cPrefix, lLock )

   LOCAL a := Array( IOUSR_METHODCOUNT ), i

   IF s_aKey == NIL
      s_aKey := ""
      FOR i := 0 TO 250 ; s_aKey += hb_BChar( ( i * 167 + 91 ) % 256 ) ; NEXT
      s_aKey := Replicate( s_aKey, 270 )
   ENDIF

   a[ IOUSR_EXISTS ]   := @P_Exists()
   a[ IOUSR_DELETE ]   := @P_Delete()
   a[ IOUSR_OPEN ]     := @P_Open()
   a[ IOUSR_CLOSE ]    := @P_Close()

   IF lLock
      a[ IOUSR_LOCK ]     := @P_Lock()
      a[ IOUSR_LOCKTEST ] := @P_LockTest()
   ENDIF

   a[ IOUSR_READAT ]   := @P_ReadAt()
   a[ IOUSR_WRITEAT ]  := @P_WriteAt()
   a[ IOUSR_TRUNCAT ]  := @P_TruncAt()
   a[ IOUSR_SIZE ]     := @P_Size()
   a[ IOUSR_COMMIT ]   := @P_Commit()
   IOUSR_Register( a, cPrefix )

   RETURN

STATIC FUNCTION E( x )
   IOUSR_SetError( FError() )
   RETURN x

STATIC FUNCTION P_Exists( c ) ; RETURN hb_vfExists( SubStr( c, 5 ) )
STATIC FUNCTION P_Delete( c ) ; RETURN hb_vfErase( SubStr( c, 5 ) ) == 0

STATIC FUNCTION P_Open( c, cExt, nEx )

   LOCAL n := hb_bitAnd( nEx, 0x7F )

   HB_SYMBOL_UNUSED( cExt )
   IF hb_bitAnd( nEx, 0x0200 ) != 0 ; n += FO_CREAT
   ELSEIF hb_bitAnd( nEx, 0x0400 ) != 0 ; n += FO_CREAT + FO_EXCL ; ENDIF
   RETURN E( hb_vfOpen( SubStr( c, 5 ), n ) )

STATIC FUNCTION P_Close( p ) ; RETURN hb_vfClose( p )
STATIC FUNCTION P_Lock( p, nS, nL, nT )
   RETURN E( iif( hb_bitAnd( nT, 0xFF ) == 1, hb_vfUnlock( p, nS, nL ), hb_vfLock( p, nS, nL, nT ) ) )

STATIC FUNCTION P_LockTest( p, nS, nL, nT ) ; RETURN hb_vfLockTest( p, nS, nL, nT )
STATIC FUNCTION X( c, nAt ) ; RETURN hb_strXor( c, hb_BSubStr( s_aKey, nAt % 251 + 1, hb_BLen( c ) ) )

STATIC FUNCTION P_ReadAt( p, cBuf, nLen, nAt )

   LOCAL c := Space( nLen ), n := hb_vfReadAt( p, @c, nLen, nAt )

   E( n )
   IF n > 0
      cBuf := hb_BPadR( X( hb_BLeft( c, n ), nAt ), nLen )
   ENDIF
   RETURN n

STATIC FUNCTION P_WriteAt( p, cBuf, nLen, nAt ) ; RETURN E( hb_vfWriteAt( p, X( cBuf, nAt ), nLen, nAt ) )
STATIC FUNCTION P_TruncAt( p, n ) ; RETURN E( hb_vfTrunc( p, n ) )
STATIC FUNCTION P_Size( p ) ; RETURN E( hb_vfSize( p ) )
STATIC FUNCTION P_Commit( p ) ; hb_vfCommit( p ) ; RETURN E( NIL )
