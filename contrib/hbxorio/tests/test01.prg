REQUEST HB_XORIO

PROCEDURE Main()

   LOCAL a
   FIELD CAMPO01

// memowrit( "test.txt", "stringa" )
// memowrit( "xor:testxor.txt", "stringa" )

// ? "test.txt", memoread("test.txt" )
// ? "testxor.txt", memoread("testxor.txt" )
// ? "xor:testxor.txt", memoread("xor:testxor.txt" )
// c := memoread("xor:testxor.txt" )

   a := {}

   AAdd( a, { "CAMPO01", "C", 10, 0 } )

   // dbCreate( "db", a )
   dbCreate( "xor:dbxor", a )

   USE ( "xor:dbxor" )

   APPEND BLANK
   REPLACE CAMPO01 WITH "1234567890"

   CLOSE DATABASES

   USE ( "xor:dbxor" )
   ? CAMPO01
