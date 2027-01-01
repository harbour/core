#require "rddsql"
#require "sddsqlt3"
#require "hbsqlit3"
#require "hbxorio"

#include "dbinfo.ch"
#include "rddsys.ch"

REQUEST SDDSQLITE3, SQLMIX, HB_XORIO, HB_CODEPAGE_PLISO

PROCEDURE Main()

   LOCAL d := hb_DirSepAdd( hb_DirTemp() ) + "sdd" + hb_ps() + hb_ntos( hb_MilliSeconds() )
   LOCAL n, aT := {}, i, cPol

   hb_dirBuild( d )
   rddSetDefault( "SQLMIX" )
   hb_cdpSelect( "PLISO" )
   Set( _SET_OSCODEPAGE, "UTF8" )
   cPol := hb_UTF8ToStr( "żółw" )
   ? "not registered yet, name 'harbour' refused:", rddInfo( RDDI_CONNECT, { "SQLITE3", "xor:" + d + "z", "harbour" } ) == 0

   hb_sqlite3_vfs_register()
   ? "per connection  xor:", Use( { "SQLITE3", "xor:" + d + "a" + cPol, "harbour" } ), Enc( d + "a" + cPol )
   ? "no 3rd item, native:", Use( { "SQLITE3", d + "b" } ), ! Enc( d + "b" )
   ? "THREAD: scope   xor:", Use( { "THREAD:SQLITE3", "xor:" + d + "c", "harbour" } ), Enc( d + "c" )
   ? "unknown VFS refused:", rddInfo( RDDI_CONNECT, { "SQLITE3", d + "x", "nosuch" } ) == 0

   hb_sqlite3_vfs_register( .T. )
   ? "default .T.     xor:", Use( { "SQLITE3", "xor:" + d + "d" + cPol } ), Enc( d + "d" + cPol )
   ? "default .T.  :memory:", Use( { "SQLITE3", ":memory:" } )

   FOR i := 1 TO 6
      AAdd( aT, hb_threadStart( {| x | rddSetDefault( "SQLMIX" ), Use( { "THREAD:SQLITE3", "xor:" + d + "t" + hb_ntos( x ) } ) }, i ) )
   NEXT

   n := 0
   AEval( aT, {| t, x | x := NIL, iif( hb_threadJoin( t, @x ) .AND. HB_ISLOGICAL( x ) .AND. x, n++, NIL ) } )
   ? "6 threads, own connections ok:", n
   ? "default .T.  wrong unix-only VFS still selectable:", Use( { "SQLITE3", d + "u", "unix" } )
   hb_sqlite3_vfs_register( .F. )
   ? "after .F. xor: goes to native VFS, refused:", rddInfo( RDDI_CONNECT, { "SQLITE3", "xor:" + d + "e" } ) == 0 .OR. ! hb_vfExists( d + "e" )

   RETURN

STATIC FUNCTION Use( a )

   LOCAL h := rddInfo( RDDI_CONNECT, a ), l

   IF Empty( h )
      RETURN .F.
   ENDIF

   rddInfo( RDDI_EXECUTE, "CREATE TABLE t(a TEXT, n INTEGER)",, h )
   rddInfo( RDDI_EXECUTE, "INSERT INTO t VALUES('SECRETMARK',1),('second',2)",, h )
   dbUseArea( .T., "SQLMIX", "SELECT a,n FROM t ORDER BY n", "W",,,, h )
   l := RTrim( W->a ) == "SECRETMARK"
   dbGoBottom()                 // SQLMIX fetches records on demand
   l := l .AND. LastRec() == 2 .AND. RTrim( W->a ) == "second"

   IF ! l
      ? "   data:", LastRec(), hb_ValToExp( W->a )
   ENDIF

   dbCloseArea()

   IF ! rddInfo( RDDI_DISCONNECT,,, h )
      ? "   disconnect failed"
      l := .F.
   ENDIF

   RETURN l

STATIC FUNCTION Enc( f )

   LOCAL c := hb_MemoRead( f )

   RETURN ! Empty( c ) .AND. ! "SECRETMARK" $ c .AND. ! "SQLite" $ c
