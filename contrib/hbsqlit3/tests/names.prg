#require "hbsqlit3"
#require "hbxorio"

#include "hbsqlit3.ch"

REQUEST HB_CODEPAGE_PLISO, HB_CODEPAGE_UTF8EX, HB_XORIO

PROCEDURE Main()

   LOCAL d := hb_DirSepAdd( hb_DirTemp() ) + "cpt3" + hb_ps(), db, n, x

   hb_DirBuild( d )
   AEval( hb_vfDirectory( d + "*" ), {| a | hb_vfErase( d + a[ 1 ] ) } )
   hb_cdpSelect( "PLISO" )
   Set( _SET_OSCODEPAGE, "UTF8" )
   hb_sqlite3_vfs_register( .T. )
   n := hb_UTF8ToStr( "żółw.db" )
   db := sqlite3_open( d + n, .T. )
   ? "default VFS sqlite3_open create:", sqlite3_exec( db, "CREATE TABLE t(a)" ) == 0 .AND. hb_vfExists( d + n )
   x := sqlite3_db_filename( db, "main" )
   ? "db_filename in program code page:", x == d + n
   ? "ATTACH unmappable name refused, rc:", sqlite3_exec( db, hb_BChar( 32 ) + "ATTACH CAST(x'" + hb_StrToHex( d + hb_BChar( 0xE6 ) + hb_BChar( 0x97 ) + hb_BChar( 0xA5 ) ) + "' AS TEXT) AS j; CREATE TABLE j.t(a)" )
   db := NIL
   ? "sqlite3_open existing, no create:", ! Empty( sqlite3_open( d + n, .F. ) )
   ? "sqlite3_open missing, no create refused:", Empty( sqlite3_open( d + "nie" + n, .F. ) )
#ifndef __PLATFORM__WINDOWS
   hb_vfErase( d + "link.db" ) ; hb_vfLinkSym( d + n, d + "link.db" )
   db := sqlite3_open( d + "link.db", .F. )
#else
   db := sqlite3_open( d + n, .F. )
#endif
   ? "symlink resolved to real name:", sqlite3_db_filename( db, "main" ) == d + n
   sqlite3_exec( db, "BEGIN; INSERT INTO t VALUES(1)" )
   ? "journal next to the real file:", hb_vfExists( d + n + "-journal" )
   ? "commit:", sqlite3_exec( db, "COMMIT" ) == 0, " journal removed:", ! hb_vfExists( d + n + "-journal" )
   db := sqlite3_open_v2( "file:xor:" + d + "%C5%BC.db?vfs=harbour", hb_bitOr( 6, SQLITE_OPEN_URI ) )
   ? "URI with %-escapes:", sqlite3_exec( db, "CREATE TABLE t(a)" ) == 0 .AND. hb_vfExists( d + hb_UTF8ToStr( "ż" ) + ".db" )

   RETURN
