/* hbxorio tests: one handle used by many threads, zero length write, big blocks */
#include "fileio.ch"

REQUEST HB_XORIO

#define THREADS 8
#define BLOCK   6000
#define ROUNDS  400

PROCEDURE Main()

   LOCAL f := hb_DirSepAdd( hb_DirTemp() ) + "xt.bin", h, a := {}, i, j, c, nBad := 0, n

   hb_vfErase( f )
   h := hb_vfOpen( "xor:" + f, FO_CREAT + FO_TRUNC + FO_READWRITE )

   FOR i := 1 TO THREADS
      AAdd( a, hb_threadStart( {| x | Writer( h, x ) }, i ) )
   NEXT

   AEval( a, {| t | hb_threadJoin( t ) } )
   c := Space( BLOCK )

   FOR i := 1 TO THREADS
      FOR j := 0 TO ROUNDS - 1
         hb_vfReadAt( h, @c, BLOCK, ( j * THREADS + i - 1 ) * BLOCK )
         IF ! c == Replicate( Chr( 64 + i ), BLOCK )
            nBad++
         ENDIF
      NEXT
   NEXT

   ? "threads on one handle, damaged blocks:", nBad, "of", THREADS * ROUNDS
   hb_vfClose( h )

   FOR EACH n IN { 1, 7999, 8000, 8001, 65535, 65536, 65537, 1000003 }
      c := hb_randStr( n )
      hb_vfClose( T( "xor:" + f, c ) )
      IF ! hb_MemoRead( "xor:" + f ) == c .OR. ! hb_strXor( hb_MemoRead( f ), 42 ) == c
         ? "size", n, "FAILED"
      ENDIF
   NEXT

   ? "sizes up to 1000003 checked"
   FOR EACH c IN { "", "xor:" }
      h := T( c + f, "0123456789" )
      hb_vfSeek( h, 4, FS_SET )
      hb_vfWrite( h, "", 0 )
      ? PadR( c, 5 ), "zero length write at 4, file size:", hb_vfSize( h )
      hb_vfClose( h )
   NEXT
   hb_vfErase( f )

   RETURN

STATIC FUNCTION T( f, c )

   LOCAL h := hb_vfOpen( f, FO_CREAT + FO_TRUNC + FO_READWRITE )

   hb_vfWrite( h, c )

   RETURN h

STATIC PROCEDURE Writer( h, x )

   LOCAL c := Replicate( Chr( 64 + x ), BLOCK ), j

   FOR j := 0 TO ROUNDS - 1
      hb_vfWriteAt( h, c, BLOCK, ( j * THREADS + x - 1 ) * BLOCK )
   NEXT

   RETURN
