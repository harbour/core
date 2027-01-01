/* netio tests of SQLite VFS "harbour": net <mode> <port> <file>
 *
 *    net srv  1234            start server, files are in "net" subdirectory of TEMP
 *    net init 1234 net:abc    create database
 *    net inc  1234 net:abc    increment counter 50 times, run few at once
 *    net sum  1234 net:abc    show counter and check integrity
 *    net try  1234 net:abc    single write, 5 means: database is locked
 *    net hold 1234 net:abc    keep exclusive lock, kill it to test lock release
 *    net idle 1234 net:abc    keep the database open
 *    net drop 1234 net:abc    write in a loop, stop the server to test lost connection
 *                             (dropq - the same with default error handler)
 */

#require "hbsqlit3"
#require "hbnetio"

#include "hbsqlit3.ch"

PROCEDURE Main( cMode, cPort, cName )

   LOCAL s, db, r, i, nSub, d

   hb_sqlite3_vfs_register()

   IF cMode == "srv"
      hb_DirBuild( d := hb_DirSepAdd( hb_DirTemp() ) + "net" )
      ? d
      s := netio_MTServer( Val( cPort ), "127.0.0.1", d )
      ? "listen", ! Empty( s )
      DO WHILE .T.
         hb_idleSleep( 1 )
      ENDDO
   ENDIF

   IF ! netio_Connect( "127.0.0.1", Val( cPort ) )
      ? "no connection"
      RETURN
   ENDIF

   db := sqlite3_open_v2( cName, hb_bitOr( SQLITE_OPEN_READWRITE, SQLITE_OPEN_CREATE ), "harbour" )
   IF Empty( db )
      ? "cannot open", cName, "file error:", FError()
      RETURN
   ENDIF

   SWITCH cMode
   CASE "inc"
      sqlite3_busy_timeout( db, 60000 )
      FOR i := 1 TO 50
         r := sqlite3_exec( db, "UPDATE c SET n=n+1" )
         IF r != 0
            ? "err", r
         ENDIF
      NEXT
      EXIT
   CASE "init"
      ? "init", sqlite3_exec( db, "CREATE TABLE c(n); INSERT INTO c VALUES(0); CREATE TABLE big(a)" ), sqlite3_errmsg( db )
      EXIT
   CASE "sum"
      r := sqlite3_get_table( db, "SELECT (SELECT n FROM c) AS n, (SELECT count(*) FROM big) AS rows, (SELECT * FROM pragma_integrity_check) AS chk" )
      ? hb_ValToExp( r ), sqlite3_errmsg( db )
      EXIT
   CASE "try"
      ? "write rc:", sqlite3_exec( db, "UPDATE c SET n=n+1" ), sqlite3_errmsg( db )
      EXIT
   CASE "idle"
      sqlite3_exec( db, "SELECT * FROM c" )
      hb_idleSleep( 60 )
      EXIT
   CASE "hold"
      sqlite3_exec( db, "BEGIN EXCLUSIVE; UPDATE c SET n=n+1000" )
      hb_idleSleep( 60 )
      EXIT
   CASE "drop"
      ErrorBlock( {| e | iif( nSub == NIL, nSub := e:subCode, NIL ), Break( e ) } )
   CASE "dropq"
      sqlite3_exec( db, "PRAGMA cache_size=5" )

      FOR i := 1 TO 100000
         s := -1
         BEGIN SEQUENCE
            s := sqlite3_exec( db, "BEGIN; INSERT INTO big WITH RECURSIVE x(i) AS(SELECT 1 UNION ALL SELECT i+1 FROM x WHERE i<100) SELECT hex(randomblob(500)) FROM x; COMMIT" )
         RECOVER
            ? "recovered from NETIO error", nSub
         END SEQUENCE
         IF s != 0
            EXIT
         ENDIF
      NEXT

      ? "rc", s, "rows committed before drop:", ( i - 1 ) * 100

      EXIT
   ENDSWITCH

   RETURN
