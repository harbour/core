REQUEST HB_XORIO

PROCEDURE Main()

   LOCAL d := hb_DirSepAdd( hb_DirTemp() ) + "xcp", c := hb_randStr( 200000 )

   hb_MemoWrit( d + "1", c )
   ? "plain -> xor:", hb_vfCopyFile( d + "1", "xor:" + d + "2" ), hb_MemoRead( "xor:" + d + "2" ) == c, ! hb_MemoRead( d + "2" ) == c
   ? "xor: -> xor: ", hb_vfCopyFile( "xor:" + d + "2", "xor:" + d + "3" ), hb_MemoRead( "xor:" + d + "3" ) == c
   ? "xor: -> plain", hb_vfCopyFile( "xor:" + d + "3", d + "4" ), hb_MemoRead( d + "4" ) == c

   RETURN
