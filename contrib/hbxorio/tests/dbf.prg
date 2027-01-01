/* DBF + CDX + FPT on "xor0:" */
REQUEST HB_XORIO, DBFCDX

PROCEDURE Main()

   LOCAL d := hb_DirSepAdd( hb_DirTemp() ) + "xdbf", i, l := .T.

   AEval( { ".dbf", ".cdx", ".fpt" }, {| e | hb_vfErase( d + e ) } )
   dbCreate( "xor0:" + d + ".dbf", { { "N", "N", 8, 0 }, { "C", "C", 20, 0 }, { "M", "M", 10, 0 } }, "DBFCDX" )
   USE ( "xor0:" + d + ".dbf" ) VIA "DBFCDX" ALIAS T EXCLUSIVE
   INDEX ON FIELD->C TAG C

   FOR i := 1 TO 3000
      dbAppend()
      FIELD->N := i
      FIELD->C := "SECRETMARK" + hb_ntos( i * 7919 % 100003 )
      FIELD->M := Replicate( "memo" + hb_ntos( i ), 20 )
   NEXT

   USE
   USE ( "xor0:" + d + ".dbf" ) VIA "DBFCDX" ALIAS T SHARED
   ordSetFocus( "C" )

   FOR i := 1 TO 3000
      IF ! dbSeek( "SECRETMARK" + hb_ntos( i * 7919 % 100003 ) ) .OR. ! T->M == Replicate( "memo" + hb_ntos( T->N ), 20 )
         l := .F.
      ENDIF
   NEXT

   USE

   ? "DBF, index and memo ok:", l
   AEval( { ".dbf", ".cdx", ".fpt" }, {| e, c | c := hb_MemoRead( d + e ), QOut( d + e, hb_BLen( c ), "readable:", "SECRETMARK" $ c .OR. "memo1" $ c ) } )

   RETURN
