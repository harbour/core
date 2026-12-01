/* Generated from the documentation (doc/en/*.txt) - do not edit.
 * Runs every example of the documentation and compares the result
 * with the value shown after // --> */

#require "hbnumpy"

#pragma -w1

STATIC s_nPass := 0, s_nFail := 0

PROCEDURE Main()

   nd_Seed( 2026 )

   Ex000()
   Ex001()
   Ex002()
   Ex003()
   Ex004()
   Ex005()
   Ex006()
   Ex007()
   Ex008()
   Ex009()
   Ex010()
   Ex011()
   Ex012()
   Ex013()
   Ex014()
   Ex015()
   Ex016()
   Ex017()
   Ex018()
   Ex019()
   Ex020()
   Ex021()
   Ex022()
   Ex023()
   Ex024()
   Ex025()
   Ex026()
   Ex027()
   Ex028()
   Ex029()
   Ex030()
   Ex031()
   Ex032()
   Ex033()
   Ex034()
   Ex035()
   Ex036()
   Ex037()
   Ex038()
   Ex039()
   Ex040()
   Ex041()
   Ex042()
   Ex043()
   Ex044()
   Ex045()
   Ex046()
   Ex047()
   Ex048()
   Ex049()
   Ex050()
   Ex051()
   Ex052()
   Ex053()
   Ex054()
   Ex055()
   Ex056()
   Ex057()
   Ex058()
   Ex059()
   Ex060()
   Ex061()
   Ex062()
   Ex063()
   Ex064()
   Ex065()
   Ex066()
   Ex067()
   Ex068()
   Ex069()
   Ex070()
   Ex071()
   Ex072()
   Ex073()
   Ex074()
   Ex075()
   Ex076()
   Ex077()
   Ex078()
   Ex079()
   Ex080()
   Ex081()
   Ex082()
   Ex083()
   Ex084()
   Ex085()
   Ex086()
   Ex087()
   Ex088()
   Ex089()
   Ex090()
   Ex091()
   Ex092()
   Ex093()
   Ex094()
   Ex095()
   Ex096()
   Ex097()
   Ex098()
   Ex099()
   Ex100()
   Ex101()
   Ex102()
   Ex103()
   Ex104()
   Ex105()
   Ex106()
   Ex107()
   Ex108()
   Ex109()
   Ex110()
   Ex111()
   Ex112()
   Ex113()
   Ex114()
   Ex115()
   Ex116()
   Ex117()
   Ex118()
   Ex119()
   Ex120()
   Ex121()
   Ex122()
   Ex123()
   Ex124()
   Ex125()
   Ex126()
   Ex127()
   Ex128()
   Ex129()
   Ex130()
   Ex131()
   Ex132()
   Ex133()
   Ex134()
   Ex135()
   Ex136()
   Ex137()
   Ex138()
   Ex139()
   Ex140()
   Ex141()
   Ex142()
   Ex143()
   Ex144()
   Ex145()
   Ex146()
   Ex147()
   Ex148()
   Ex149()
   Ex150()
   Ex151()
   Ex152()
   Ex153()
   Ex154()
   Ex155()
   Ex156()
   Ex157()
   Ex158()
   Ex159()
   Ex160()
   Ex161()
   Ex162()
   Ex163()
   Ex164()
   Ex165()
   Ex166()
   Ex167()
   Ex168()
   Ex169()
   Ex170()
   Ex171()
   Ex172()
   Ex173()
   Ex174()
   Ex175()
   Ex176()
   Ex177()
   Ex178()
   Ex179()
   Ex180()
   Ex181()
   Ex182()
   Ex183()
   Ex184()
   Ex185()

   ? "documentation examples passed:", hb_ntos( s_nPass ), " failed:", hb_ntos( s_nFail )
   ErrorLevel( iif( s_nFail == 0, 0, 1 ) )

   RETURN

STATIC PROCEDURE ExCheck( cName, xGot, xExp )

   LOCAL lOk

   IF ValType( xGot ) == "N" .AND. ValType( xExp ) == "N"
      lOk := Abs( xGot - xExp ) <= 0.0000001 * Max( 1, Abs( xExp ) )
   ELSE
      lOk := ValType( xGot ) == ValType( xExp ) .AND. xGot == xExp
   ENDIF
   IF lOk
      ++s_nPass
   ELSE
      ++s_nFail
      ? "FAIL:", cName, "got:", hb_ValToExp( xGot ), "expected:", hb_ValToExp( xExp )
   ENDIF

   RETURN

STATIC PROCEDURE Ex000()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   ExCheck( "nd_Create() #1", nd_ToString( nd_Create( { 2, 3 }, 7 ) ), "[[7, 7, 7], [7, 7, 7]]" )
   ExCheck( "nd_Create() #2", nd_ToString( nd_Create( 3 ) ), "[0, 0, 0]" )

   RETURN

STATIC PROCEDURE Ex001()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   ExCheck( "nd_Zeros() #1", nd_ToString( nd_Zeros( 3 ) ), "[0, 0, 0]" )

   RETURN

STATIC PROCEDURE Ex002()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   ExCheck( "nd_Ones() #1", nd_ToString( nd_Ones( { 2, 2 } ) ), "[[1, 1], [1, 1]]" )

   RETURN

STATIC PROCEDURE Ex003()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   ExCheck( "nd_Eye() #1", nd_ToString( nd_Eye( 2 ) ), "[[1, 0], [0, 1]]" )
   ExCheck( "nd_Eye() #2", nd_ToString( nd_Eye( 2, 3 ) ), "[[1, 0, 0], [0, 1, 0]]" )

   RETURN

STATIC PROCEDURE Ex004()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   x := nd_FromArray( { { 1, 2, 3 }, { 4, 5, 6 } } )
   ExCheck( "nd_FromArray() #1", hb_ValToExp( nd_Shape( x ) ), "{2, 3}" )
   ExCheck( "nd_FromArray() #2", nd_Get( x, 2, 3 ), 6 )

   RETURN

STATIC PROCEDURE Ex005()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   a := nd_ToArray( nd_FromArray( { { 1, 2 }, { 3, 4 } } ) )
   ExCheck( "nd_ToArray() #1", a[ 2 ][ 1 ], 3 )
   ExCheck( "nd_ToArray() #2", Len( a ), 2 )

   RETURN

STATIC PROCEDURE Ex006()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   ExCheck( "nd_Range() #1", nd_ToString( nd_Range( 1, 5 ) ), "[1, 2, 3, 4, 5]" )
   ExCheck( "nd_Range() #2", nd_ToString( nd_Range( 0, 1, 0.25 ) ), "[0, 0.25, 0.5, 0.75, 1]" )
   ExCheck( "nd_Range() #3", nd_ToString( nd_Range( 5, 1, -2 ) ), "[5, 3, 1]" )

   RETURN

STATIC PROCEDURE Ex007()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   ExCheck( "nd_Linspace() #1", nd_ToString( nd_Linspace( 0, 1, 5 ) ), "[0, 0.25, 0.5, 0.75, 1]" )

   RETURN

STATIC PROCEDURE Ex008()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   x := nd_Ones( 2 )
   y := nd_Copy( x )
   nd_Fill( y, 5 )
   ExCheck( "nd_Copy() #1", nd_ToString( x ), "[1, 1]" )

   RETURN

STATIC PROCEDURE Ex009()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   ExCheck( "nd_IsND() #1", nd_IsND( nd_Zeros( 1 ) ), .T. )
   ExCheck( "nd_IsND() #2", nd_IsND( { 1 } ), .F. )

   RETURN

STATIC PROCEDURE Ex010()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   ExCheck( "nd_Shape() #1", hb_ValToExp( nd_Shape( nd_Zeros( { 2, 3, 4 } ) ) ), "{2, 3, 4}" )

   RETURN

STATIC PROCEDURE Ex011()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   ExCheck( "nd_NDim() #1", nd_NDim( nd_Zeros( { 2, 3, 4 } ) ), 3 )

   RETURN

STATIC PROCEDURE Ex012()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   ExCheck( "nd_Size() #1", nd_Size( nd_Zeros( { 2, 3, 4 } ) ), 24 )

   RETURN

STATIC PROCEDURE Ex013()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   ExCheck( "nd_Len() #1", nd_Len( nd_Zeros( { 2, 3 } ) ), 2 )

   RETURN

STATIC PROCEDURE Ex014()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   ExCheck( "nd_ToString() #1", nd_ToString( nd_FromArray( { 1.5, 2 } ) ), "[1.5, 2]" )
   ExCheck( "nd_ToString() #2", nd_ToString( nd_FromArray( { 1.5, 2 } ), 2 ), "[1.50, 2.00]" )
   ExCheck( "nd_ToString() #3", nd_ToString( nd_Div( nd_FromArray( { 1, 0 } ), 0 ) ), "[inf, nan]" )

   RETURN

STATIC PROCEDURE Ex015()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   ExCheck( "nd_Val() #1", nd_Val( "-2.5e+3" ), -2500 )
   ExCheck( "nd_Val() #2", nd_Val( "4.33E-36" ) * 10 ^ 36, 4.33 )

   RETURN

STATIC PROCEDURE Ex016()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   ExCheck( "nd_Str() #1", nd_Str( nd_Val( "4.33E-36" ) ), "4.33e-36" )
   ExCheck( "nd_Str() #2", nd_Str( 123.456 ), "123.456" )

   RETURN

STATIC PROCEDURE Ex017()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   m := nd_FromArray( { { 1, 2, 3 }, { 4, 5, 6 } } )
   ExCheck( "nd_Get() #1", nd_Get( m, 2, 3 ), 6 )
   ExCheck( "nd_Get() #2", nd_Get( m, -1, -1 ), 6 )
   ExCheck( "nd_Get() #3", nd_ToString( nd_Get( m, 1 ) ), "[1, 2, 3]" )

   RETURN

STATIC PROCEDURE Ex018()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   m := nd_FromArray( { { 1, 2, 3 }, { 4, 5, 6 } } )
   nd_Set( m, 1, 1, 9 )
   nd_Set( m, 2, 0 )
   ExCheck( "nd_Set() #1", nd_ToString( m ), "[[9, 2, 3], [0, 0, 0]]" )

   RETURN

STATIC PROCEDURE Ex019()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   x := nd_Zeros( 3 )
   nd_Fill( x, 2 )
   ExCheck( "nd_Fill() #1", nd_ToString( x ), "[2, 2, 2]" )

   RETURN

STATIC PROCEDURE Ex020()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   m := nd_FromArray( { { 1, 2, 3 }, { 4, 5, 6 }, { 7, 8, 9 } } )
   ExCheck( "nd_Slice() #1", nd_ToString( nd_Slice( m, { 1, 2 }, { 2, 3 } ) ), "[[2, 3], [5, 6]]" )
   ExCheck( "nd_Slice() #2", nd_ToString( nd_Slice( m, NIL, 2 ) ), "[2, 5, 8]" )
   ExCheck( "nd_Slice() #3", nd_ToString( nd_Slice( nd_Range( 1, 6 ), { 1, -1, 2 } ) ), "[1, 3, 5]" )

   RETURN

STATIC PROCEDURE Ex021()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   ExCheck( "nd_Reshape() #1", nd_ToString( nd_Reshape( nd_Range( 1, 6 ), { 2, -1 } ) ), "[[1, 2, 3], [4, 5, 6]]" )

   RETURN

STATIC PROCEDURE Ex022()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   ExCheck( "nd_Flatten() #1", nd_ToString( nd_Flatten( nd_Eye( 2 ) ) ), "[1, 0, 0, 1]" )

   RETURN

STATIC PROCEDURE Ex023()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   ExCheck( "nd_Transpose() #1", nd_ToString( nd_Transpose( nd_FromArray( { { 1, 2 }, { 3, 4 } } ) ) ), "[[1, 3], [2, 4]]" )

   RETURN

STATIC PROCEDURE Ex024()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   a := nd_FromArray( { { 1, 2 } } )
   b := nd_FromArray( { { 3, 4 } } )
   ExCheck( "nd_Concat() #1", nd_ToString( nd_Concat( a, b ) ), "[[1, 2], [3, 4]]" )
   ExCheck( "nd_Concat() #2", nd_ToString( nd_Concat( a, b, 2 ) ), "[[1, 2, 3, 4]]" )

   RETURN

STATIC PROCEDURE Ex025()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   ExCheck( "nd_Take() #1", nd_ToString( nd_Take( nd_FromArray( { 10, 20, 30 } ), { 3, 1 } ) ), "[30, 10]" )

   RETURN

STATIC PROCEDURE Ex026()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   x := nd_FromArray( { -1, 2, -3 } )
   ExCheck( "nd_Where() #1", nd_ToString( nd_Where( nd_GT( x, 0 ), x, 0 ) ), "[0, 2, 0]" )

   RETURN

STATIC PROCEDURE Ex027()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   x := nd_FromArray( { -1, 2, -3, 4 } )
   ExCheck( "nd_Compress() #1", nd_ToString( nd_Compress( x, nd_GT( x, 0 ) ) ), "[2, 4]" )

   RETURN

STATIC PROCEDURE Ex028()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   a := nd_FromArray( { 1, 2, 3 } )
   ExCheck( "nd_Add() #1", nd_ToString( nd_Add( a, 10 ) ), "[11, 12, 13]" )
   ExCheck( "nd_Add() #2", nd_ToString( nd_Add( nd_FromArray( { { 1 }, { 2 } } ), a ) ), "[[2, 3, 4], [3, 4, 5]]" )

   RETURN

STATIC PROCEDURE Ex029()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   a := nd_FromArray( { 1, 2, 3 } )
   ExCheck( "nd_Sub() #1", nd_ToString( nd_Sub( 10, a ) ), "[9, 8, 7]" )

   RETURN

STATIC PROCEDURE Ex030()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   a := nd_FromArray( { 1, 2, 3 } )
   ExCheck( "nd_Mul() #1", nd_ToString( nd_Mul( a, a ) ), "[1, 4, 9]" )

   RETURN

STATIC PROCEDURE Ex031()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   a := nd_FromArray( { 1, 2, 3 } )
   ExCheck( "nd_Div() #1", nd_ToString( nd_Div( a, 2 ) ), "[0.5, 1, 1.5]" )

   RETURN

STATIC PROCEDURE Ex032()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   a := nd_FromArray( { 1, 2, 3 } )
   ExCheck( "nd_Power() #1", nd_ToString( nd_Power( a, 2 ) ), "[1, 4, 9]" )
   ExCheck( "nd_Power() #2", nd_ToString( nd_Power( 2, a ) ), "[2, 4, 8]" )

   RETURN

STATIC PROCEDURE Ex033()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   ExCheck( "nd_Mod() #1", nd_ToString( nd_Mod( nd_FromArray( { 5, -5 } ), 3 ) ), "[2, 1]" )

   RETURN

STATIC PROCEDURE Ex034()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   ExCheck( "nd_Maximum() #1", nd_ToString( nd_Maximum( nd_FromArray( { 1, 2, 3 } ), 2 ) ), "[2, 2, 3]" )

   RETURN

STATIC PROCEDURE Ex035()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   ExCheck( "nd_Minimum() #1", nd_ToString( nd_Minimum( nd_FromArray( { 1, 2, 3 } ), 2 ) ), "[1, 2, 2]" )

   RETURN

STATIC PROCEDURE Ex036()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   a := nd_FromArray( { 1, 2, 3 } )
   ExCheck( "nd_GT() #1", nd_ToString( nd_GT( a, 1 ) ), "[0, 1, 1]" )

   RETURN

STATIC PROCEDURE Ex037()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   a := nd_FromArray( { 1, 2, 3 } )
   ExCheck( "nd_GE() #1", nd_ToString( nd_GE( a, 2 ) ), "[0, 1, 1]" )

   RETURN

STATIC PROCEDURE Ex038()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   a := nd_FromArray( { 1, 2, 3 } )
   ExCheck( "nd_LT() #1", nd_ToString( nd_LT( a, 2 ) ), "[1, 0, 0]" )

   RETURN

STATIC PROCEDURE Ex039()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   a := nd_FromArray( { 1, 2, 3 } )
   ExCheck( "nd_LE() #1", nd_ToString( nd_LE( a, 2 ) ), "[1, 1, 0]" )

   RETURN

STATIC PROCEDURE Ex040()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   a := nd_FromArray( { 1, 2, 3 } )
   ExCheck( "nd_EQ() #1", nd_ToString( nd_EQ( a, 2 ) ), "[0, 1, 0]" )

   RETURN

STATIC PROCEDURE Ex041()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   a := nd_FromArray( { 1, 2, 3 } )
   ExCheck( "nd_NE() #1", nd_ToString( nd_NE( a, 2 ) ), "[1, 0, 1]" )

   RETURN

STATIC PROCEDURE Ex042()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   ExCheck( "nd_Round() #1", nd_ToString( nd_Round( nd_FromArray( { 2.5, -2.5, 1.234 } ) ) ), "[3, -3, 1]" )
   ExCheck( "nd_Round() #2", nd_ToString( nd_Round( nd_FromArray( { 1.234 } ), 2 ) ), "[1.23]" )

   RETURN

STATIC PROCEDURE Ex043()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   ExCheck( "nd_Clip() #1", nd_ToString( nd_Clip( nd_FromArray( { -5, 3, 50 } ), 0, 10 ) ), "[0, 3, 10]" )

   RETURN

STATIC PROCEDURE Ex044()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   ExCheck( "nd_IsClose() #1", nd_ToString( nd_IsClose( nd_FromArray( { 0.1 + 0.2, 1 } ), 0.3 ) ), "[1, 0]" )

   RETURN

STATIC PROCEDURE Ex045()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   m := nd_FromArray( { { 4, 7 }, { 2, 6 } } )
   ExCheck( "nd_AllClose() #1", nd_AllClose( nd_MatMul( m, nd_Inv( m ) ), nd_Eye( 2 ) ), .T. )

   RETURN

STATIC PROCEDURE Ex046()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   ExCheck( "nd_ArrayEqual() #1", nd_ArrayEqual( nd_Range( 1, 3 ), nd_FromArray( { 1, 2, 3 } ) ), .T. )
   ExCheck( "nd_ArrayEqual() #2", nd_ArrayEqual( nd_Zeros( 2 ), nd_Zeros( { 2, 1 } ) ), .F. )

   RETURN

STATIC PROCEDURE Ex047()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   ExCheck( "nd_Sqrt() #1", nd_ToString( nd_Sqrt( nd_FromArray( { 1, 4, 9 } ) ) ), "[1, 2, 3]" )

   RETURN

STATIC PROCEDURE Ex048()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   ExCheck( "nd_Exp() #1", nd_ToString( nd_Exp( nd_FromArray( { 0, 1 } ) ) ), "[1, 2.718281828]" )

   RETURN

STATIC PROCEDURE Ex049()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   ExCheck( "nd_Log() #1", nd_ToString( nd_Log( nd_FromArray( { 1 } ) ) ), "[0]" )

   RETURN

STATIC PROCEDURE Ex050()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   ExCheck( "nd_Log10() #1", nd_ToString( nd_Log10( nd_FromArray( { 1, 10, 100 } ) ) ), "[0, 1, 2]" )

   RETURN

STATIC PROCEDURE Ex051()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   ExCheck( "nd_Log2() #1", nd_ToString( nd_Log2( nd_FromArray( { 1, 2, 8 } ) ) ), "[0, 1, 3]" )

   RETURN

STATIC PROCEDURE Ex052()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   ExCheck( "nd_Sin() #1", nd_ToString( nd_Sin( nd_FromArray( { 0 } ) ) ), "[0]" )

   RETURN

STATIC PROCEDURE Ex053()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   ExCheck( "nd_Cos() #1", nd_ToString( nd_Cos( nd_FromArray( { 0 } ) ) ), "[1]" )

   RETURN

STATIC PROCEDURE Ex054()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   ExCheck( "nd_Tan() #1", nd_ToString( nd_Tan( nd_FromArray( { 0 } ) ) ), "[0]" )

   RETURN

STATIC PROCEDURE Ex055()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   ExCheck( "nd_ArcSin() #1", nd_ToString( nd_ArcSin( nd_FromArray( { 0, 1 } ) ) ), "[0, 1.570796327]" )

   RETURN

STATIC PROCEDURE Ex056()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   ExCheck( "nd_ArcCos() #1", nd_ToString( nd_ArcCos( nd_FromArray( { 1 } ) ) ), "[0]" )

   RETURN

STATIC PROCEDURE Ex057()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   ExCheck( "nd_ArcTan() #1", nd_ToString( nd_ArcTan( nd_FromArray( { 1 } ) ) ), "[0.7853981634]" )

   RETURN

STATIC PROCEDURE Ex058()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   ExCheck( "nd_Sinh() #1", nd_ToString( nd_Sinh( nd_FromArray( { 0 } ) ) ), "[0]" )

   RETURN

STATIC PROCEDURE Ex059()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   ExCheck( "nd_Cosh() #1", nd_ToString( nd_Cosh( nd_FromArray( { 0 } ) ) ), "[1]" )

   RETURN

STATIC PROCEDURE Ex060()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   ExCheck( "nd_Tanh() #1", nd_ToString( nd_Tanh( nd_FromArray( { 0 } ) ) ), "[0]" )

   RETURN

STATIC PROCEDURE Ex061()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   ExCheck( "nd_Abs() #1", nd_ToString( nd_Abs( nd_FromArray( { -2, 3 } ) ) ), "[2, 3]" )

   RETURN

STATIC PROCEDURE Ex062()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   ExCheck( "nd_Floor() #1", nd_ToString( nd_Floor( nd_FromArray( { -1.5, 2.5 } ) ) ), "[-2, 2]" )

   RETURN

STATIC PROCEDURE Ex063()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   ExCheck( "nd_Ceil() #1", nd_ToString( nd_Ceil( nd_FromArray( { -1.5, 1.2 } ) ) ), "[-1, 2]" )

   RETURN

STATIC PROCEDURE Ex064()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   ExCheck( "nd_Sign() #1", nd_ToString( nd_Sign( nd_FromArray( { -3, 0, 2 } ) ) ), "[-1, 0, 1]" )

   RETURN

STATIC PROCEDURE Ex065()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   ExCheck( "nd_Negative() #1", nd_ToString( nd_Negative( nd_FromArray( { 1, -2 } ) ) ), "[-1, 2]" )

   RETURN

STATIC PROCEDURE Ex066()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   ExCheck( "nd_Square() #1", nd_ToString( nd_Square( nd_FromArray( { 2, -3 } ) ) ), "[4, 9]" )

   RETURN

STATIC PROCEDURE Ex067()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   ExCheck( "nd_Reciprocal() #1", nd_ToString( nd_Reciprocal( nd_FromArray( { 2, 4 } ) ) ), "[0.5, 0.25]" )

   RETURN

STATIC PROCEDURE Ex068()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   ExCheck( "nd_Trunc() #1", nd_ToString( nd_Trunc( nd_FromArray( { -1.7, 1.7 } ) ) ), "[-1, 1]" )

   RETURN

STATIC PROCEDURE Ex069()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   m := nd_FromArray( { { 1, 2 }, { 3, 4 } } )
   ExCheck( "nd_Sum() #1", nd_Sum( m ), 10 )
   ExCheck( "nd_Sum() #2", nd_ToString( nd_Sum( m, 1 ) ), "[4, 6]" )
   ExCheck( "nd_Sum() #3", nd_ToString( nd_Sum( m, 2 ) ), "[3, 7]" )

   RETURN

STATIC PROCEDURE Ex070()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   m := nd_FromArray( { { 1, 2 }, { 3, 4 } } )
   ExCheck( "nd_Prod() #1", nd_Prod( m ), 24 )

   RETURN

STATIC PROCEDURE Ex071()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   m := nd_FromArray( { { 1, 2 }, { 3, 4 } } )
   ExCheck( "nd_Mean() #1", nd_Mean( m ), 2.5 )
   ExCheck( "nd_Mean() #2", nd_ToString( nd_Mean( m, 2 ) ), "[1.5, 3.5]" )

   RETURN

STATIC PROCEDURE Ex072()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   m := nd_FromArray( { { 1, 2 }, { 3, 4 } } )
   ExCheck( "nd_Min() #1", nd_Min( m ), 1 )

   RETURN

STATIC PROCEDURE Ex073()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   m := nd_FromArray( { { 1, 2 }, { 3, 4 } } )
   ExCheck( "nd_Max() #1", nd_Max( m ), 4 )
   ExCheck( "nd_Max() #2", nd_ToString( nd_Max( m, 1 ) ), "[3, 4]" )

   RETURN

STATIC PROCEDURE Ex074()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   ExCheck( "nd_ArgMin() #1", nd_ArgMin( nd_FromArray( { 3, 1, 2 } ) ), 2 )

   RETURN

STATIC PROCEDURE Ex075()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   m := nd_FromArray( { { 1, 2 }, { 3, 4 } } )
   ExCheck( "nd_ArgMax() #1", nd_ArgMax( m ), 4 )
   ExCheck( "nd_ArgMax() #2", nd_ToString( nd_ArgMax( m, 2 ) ), "[2, 2]" )

   RETURN

STATIC PROCEDURE Ex076()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   ExCheck( "nd_All() #1", nd_All( nd_FromArray( { 1, 2 } ) ), .T. )

   RETURN

STATIC PROCEDURE Ex077()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   ExCheck( "nd_Any() #1", nd_Any( nd_FromArray( { 0, 0 } ) ), .F. )

   RETURN

STATIC PROCEDURE Ex078()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   ExCheck( "nd_CountNonZero() #1", nd_CountNonZero( nd_FromArray( { 0, 1, 2 } ) ), 2 )

   RETURN

STATIC PROCEDURE Ex079()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   x := nd_FromArray( { 1, 2, 3, 4 } )
   ExCheck( "nd_Var() #1", nd_Var( x ), 1.25 )
   ExCheck( "nd_Var() #2", Round( nd_Var( x, NIL, 1 ), 6 ), 1.666667 )

   RETURN

STATIC PROCEDURE Ex080()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   x := nd_FromArray( { 1, 2, 3, 4 } )
   ExCheck( "nd_Std() #1", Round( nd_Std( x ), 6 ), 1.118034 )
   ExCheck( "nd_Std() #2", Round( nd_Std( x, NIL, 1 ), 6 ), 1.290994 )

   RETURN

STATIC PROCEDURE Ex081()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   x := nd_Div( nd_FromArray( { 1, 0, 3 } ), nd_FromArray( { 1, 0, 1 } ) )
   ExCheck( "nd_NanSum() #1", nd_NanSum( x ), 4 )

   RETURN

STATIC PROCEDURE Ex082()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   x := nd_Div( nd_FromArray( { 1, 0, 3 } ), nd_FromArray( { 1, 0, 1 } ) )
   ExCheck( "nd_NanProd() #1", nd_NanProd( x ), 3 )

   RETURN

STATIC PROCEDURE Ex083()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   x := nd_Div( nd_FromArray( { 1, 0, 3 } ), nd_FromArray( { 1, 0, 1 } ) )
   ExCheck( "nd_NanMean() #1", nd_NanMean( x ), 2 )

   RETURN

STATIC PROCEDURE Ex084()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   x := nd_Div( nd_FromArray( { 1, 0, 3 } ), nd_FromArray( { 1, 0, 1 } ) )
   ExCheck( "nd_NanMin() #1", nd_NanMin( x ), 1 )

   RETURN

STATIC PROCEDURE Ex085()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   x := nd_Div( nd_FromArray( { 1, 0, 3 } ), nd_FromArray( { 1, 0, 1 } ) )
   ExCheck( "nd_NanMax() #1", nd_NanMax( x ), 3 )

   RETURN

STATIC PROCEDURE Ex086()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   x := nd_Div( nd_FromArray( { 1, 0, 3 } ), nd_FromArray( { 1, 0, 1 } ) )
   ExCheck( "nd_NanArgMin() #1", nd_NanArgMin( x ), 1 )

   RETURN

STATIC PROCEDURE Ex087()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   x := nd_Div( nd_FromArray( { 1, 0, 3 } ), nd_FromArray( { 1, 0, 1 } ) )
   ExCheck( "nd_NanArgMax() #1", nd_NanArgMax( x ), 3 )

   RETURN

STATIC PROCEDURE Ex088()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   x := nd_Div( nd_FromArray( { 1, 0, 3 } ), nd_FromArray( { 1, 0, 1 } ) )
   ExCheck( "nd_NanVar() #1", nd_NanVar( x ), 1 )

   RETURN

STATIC PROCEDURE Ex089()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   x := nd_Div( nd_FromArray( { 1, 0, 3 } ), nd_FromArray( { 1, 0, 1 } ) )
   ExCheck( "nd_NanStd() #1", nd_NanStd( x ), 1 )

   RETURN

STATIC PROCEDURE Ex090()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   x := nd_Div( nd_FromArray( { 1, 0, 3 } ), nd_FromArray( { 1, 0, 1 } ) )
   ExCheck( "nd_CountValid() #1", nd_CountValid( x ), 2 )

   RETURN

STATIC PROCEDURE Ex091()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   m := nd_FromArray( { { 1, 2 }, { 3, 4 } } )
   ExCheck( "nd_MatMul() #1", nd_ToString( nd_MatMul( m, m ) ), "[[7, 10], [15, 22]]" )
   ExCheck( "nd_MatMul() #2", nd_ToString( nd_MatMul( m, nd_Ones( 2 ) ) ), "[3, 7]" )

   RETURN

STATIC PROCEDURE Ex092()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   a := nd_FromArray( { 1, 2, 3 } )
   ExCheck( "nd_Dot() #1", nd_Dot( a, a ), 14 )

   RETURN

STATIC PROCEDURE Ex093()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   ExCheck( "nd_Outer() #1", nd_ToString( nd_Outer( nd_FromArray( { 1, 2 } ), nd_FromArray( { 1, 2, 3 } ) ) ), "[[1, 2, 3], [2, 4, 6]]" )

   RETURN

STATIC PROCEDURE Ex094()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   ExCheck( "nd_Det() #1", Round( nd_Det( nd_FromArray( { { 4, 3 }, { 6, 3 } } ) ), 10 ), -6 )

   RETURN

STATIC PROCEDURE Ex095()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   a := nd_FromArray( { { 4, 3 }, { 6, 3 } } )
   ExCheck( "nd_Solve() #1", nd_AllClose( nd_Solve( a, nd_FromArray( { 10, 12 } ) ), nd_FromArray( { 1, 2 } ) ), .T. )

   RETURN

STATIC PROCEDURE Ex096()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   a := nd_FromArray( { { 4, 7 }, { 2, 6 } } )
   ExCheck( "nd_Inv() #1", nd_AllClose( nd_Inv( a ), nd_FromArray( { { 0.6, -0.7 }, { -0.2, 0.4 } } ) ), .T. )

   RETURN

STATIC PROCEDURE Ex097()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   ExCheck( "nd_MatrixPower() #1", nd_ToString( nd_MatrixPower( nd_FromArray( { { 1, 1 }, { 1, 0 } } ), 5 ) ), "[[8, 5], [5, 3]]" )

   RETURN

STATIC PROCEDURE Ex098()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   a := nd_FromArray( { { 4, 3 }, { 6, 3 } } )
   r := nd_LU( a )
   ExCheck( "nd_LU() #1", nd_AllClose( nd_MatMul( nd_MatMul( r[ 1 ], r[ 2 ] ), r[ 3 ] ), a ), .T. )

   RETURN

STATIC PROCEDURE Ex099()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   l := nd_Cholesky( nd_FromArray( { { 4, 2 }, { 2, 3 } } ) )
   ExCheck( "nd_Cholesky() #1", nd_ToString( l ), "[[2, 0], [1, 1.414213562]]" )

   RETURN

STATIC PROCEDURE Ex100()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   a := nd_FromArray( { { 1, 2 }, { 3, 4 }, { 5, 6 } } )
   r := nd_QR( a )
   ExCheck( "nd_QR() #1", nd_AllClose( nd_MatMul( r[ 1 ], r[ 2 ] ), a ), .T. )
   ExCheck( "nd_QR() #2", nd_AllClose( nd_MatMul( nd_Transpose( r[ 1 ] ), r[ 1 ] ), nd_Eye( 2 ) ), .T. )

   RETURN

STATIC PROCEDURE Ex101()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   s := nd_FromArray( { { 2, 1 }, { 1, 2 } } )
   r := nd_EigH( s )
   ExCheck( "nd_EigH() #1", nd_AllClose( r[ 1 ], nd_FromArray( { 1, 3 } ) ), .T. )
   ExCheck( "nd_EigH() #2", nd_AllClose( nd_MatMul( s, r[ 2 ] ), nd_Mul( r[ 2 ], r[ 1 ] ) ), .T. )

   RETURN

STATIC PROCEDURE Ex102()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   ExCheck( "nd_EigValsH() #1", nd_AllClose( nd_EigValsH( nd_FromArray( { { 2, 1 }, { 1, 2 } } ) ), nd_FromArray( { 1, 3 } ) ), .T. )

   RETURN

STATIC PROCEDURE Ex103()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   r := nd_Eig( nd_FromArray( { { 0, -1 }, { 1, 0 } } ) )
   ExCheck( "nd_Eig() #1", nd_ToString( r[ 1 ] ), "[0, 0]" )
   ExCheck( "nd_Eig() #2", nd_ToString( r[ 2 ] ), "[1, -1]" )

   RETURN

STATIC PROCEDURE Ex104()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   r := nd_EigVals( nd_FromArray( { { 2, 0 }, { 0, 3 } } ) )
   ExCheck( "nd_EigVals() #1", nd_ToString( r[ 1 ] ), "[2, 3]" )

   RETURN

STATIC PROCEDURE Ex105()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   a := nd_FromArray( { { 3, 0 }, { 0, 4 } } )
   r := nd_SVD( a )
   ExCheck( "nd_SVD() #1", nd_ToString( r[ 2 ] ), "[4, 3]" )
   ExCheck( "nd_SVD() #2", nd_AllClose( nd_MatMul( nd_Mul( r[ 1 ], r[ 2 ] ), r[ 3 ] ), a ), .T. )

   RETURN

STATIC PROCEDURE Ex106()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   ExCheck( "nd_MatrixRank() #1", nd_MatrixRank( nd_FromArray( { { 1, 2 }, { 2, 4 } } ) ), 1 )

   RETURN

STATIC PROCEDURE Ex107()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   ExCheck( "nd_Cond() #1", Round( nd_Cond( nd_Eye( 3 ) ), 10 ), 1 )

   RETURN

STATIC PROCEDURE Ex108()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   a := nd_FromArray( { { 1, 2 }, { 3, 4 }, { 5, 6 } } )
   ExCheck( "nd_Pinv() #1", nd_AllClose( nd_MatMul( nd_MatMul( a, nd_Pinv( a ) ), a ), a ), .T. )

   RETURN

STATIC PROCEDURE Ex109()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   a := nd_FromArray( { { 0, 1 }, { 1, 1 }, { 2, 1 } } )
   ExCheck( "nd_LstSq() #1", nd_AllClose( nd_LstSq( a, nd_FromArray( { 1, 3, 5 } ) ), nd_FromArray( { 2, 1 } ) ), .T. )

   RETURN

STATIC PROCEDURE Ex110()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   v := nd_FromArray( { 3, -4 } )
   ExCheck( "nd_Norm() #1", nd_Norm( v ), 5 )
   ExCheck( "nd_Norm() #2", nd_Norm( v, 1 ), 7 )
   ExCheck( "nd_Norm() #3", nd_Norm( v, "inf" ), 4 )

   RETURN

STATIC PROCEDURE Ex111()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   m := nd_FromArray( { { 1, 2 }, { 3, 4 } } )
   ExCheck( "nd_Trace() #1", nd_Trace( m ), 5 )

   RETURN

STATIC PROCEDURE Ex112()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   ExCheck( "nd_Diag() #1", nd_ToString( nd_Diag( nd_FromArray( { 1, 2 } ) ) ), "[[1, 0], [0, 2]]" )
   m := nd_FromArray( { { 1, 2 }, { 3, 4 } } )
   ExCheck( "nd_Diag() #2", nd_ToString( nd_Diag( m ) ), "[1, 4]" )

   RETURN

STATIC PROCEDURE Ex113()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   m := nd_FromArray( { { 1, 2 }, { 3, 4 } } )
   ExCheck( "nd_Triu() #1", nd_ToString( nd_Triu( m ) ), "[[1, 2], [0, 4]]" )
   ExCheck( "nd_Triu() #2", nd_ToString( nd_Triu( m, 1 ) ), "[[0, 2], [0, 0]]" )

   RETURN

STATIC PROCEDURE Ex114()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   m := nd_FromArray( { { 1, 2 }, { 3, 4 } } )
   ExCheck( "nd_Tril() #1", nd_ToString( nd_Tril( m ) ), "[[1, 0], [3, 4]]" )
   ExCheck( "nd_Tril() #2", nd_ToString( nd_Tril( m, -1 ) ), "[[0, 0], [3, 0]]" )

   RETURN

STATIC PROCEDURE Ex115()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   ExCheck( "nd_Sort() #1", nd_ToString( nd_Sort( nd_FromArray( { 3, 1, 2 } ) ) ), "[1, 2, 3]" )
   m := nd_FromArray( { { 1, 5, 3 }, { 4, 2, 6 } } )
   ExCheck( "nd_Sort() #2", nd_ToString( nd_Sort( m ) ), "[[1, 3, 5], [2, 4, 6]]" )
   ExCheck( "nd_Sort() #3", nd_ToString( nd_Sort( m, 1 ) ), "[[1, 2, 3], [4, 5, 6]]" )

   RETURN

STATIC PROCEDURE Ex116()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   x := nd_FromArray( { 30, 10, 20 } )
   ExCheck( "nd_ArgSort() #1", nd_ToString( nd_ArgSort( x ) ), "[2, 3, 1]" )
   ExCheck( "nd_ArgSort() #2", nd_ToString( nd_Take( x, nd_ArgSort( x ) ) ), "[10, 20, 30]" )

   RETURN

STATIC PROCEDURE Ex117()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   s := nd_FromArray( { 1, 2, 2, 3 } )
   ExCheck( "nd_SearchSorted() #1", nd_SearchSorted( s, 2 ), 2 )
   ExCheck( "nd_SearchSorted() #2", nd_SearchSorted( s, 2, "right" ), 4 )

   RETURN

STATIC PROCEDURE Ex118()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   x := nd_FromArray( { 3, 1, 3, 2, 3 } )
   ExCheck( "nd_Unique() #1", nd_ToString( nd_Unique( x ) ), "[1, 2, 3]" )
   ExCheck( "nd_Unique() #2", nd_ToString( nd_Unique( x, .T. )[ 2 ] ), "[1, 1, 3]" )

   RETURN

STATIC PROCEDURE Ex119()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   ExCheck( "nd_CumSum() #1", nd_ToString( nd_CumSum( nd_FromArray( { 1, 2, 3, 4 } ) ) ), "[1, 3, 6, 10]" )

   RETURN

STATIC PROCEDURE Ex120()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   x := nd_Div( nd_FromArray( { 1, 0, 3 } ), nd_FromArray( { 1, 0, 1 } ) )
   ExCheck( "nd_NanCumSum() #1", nd_ToString( nd_NanCumSum( x ) ), "[1, 1, 4]" )

   RETURN

STATIC PROCEDURE Ex121()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   ExCheck( "nd_CumProd() #1", nd_ToString( nd_CumProd( nd_FromArray( { 1, 2, 3, 4 } ) ) ), "[1, 2, 6, 24]" )

   RETURN

STATIC PROCEDURE Ex122()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   x := nd_Div( nd_FromArray( { 1, 0, 3 } ), nd_FromArray( { 1, 0, 1 } ) )
   ExCheck( "nd_NanCumProd() #1", nd_ToString( nd_NanCumProd( x ) ), "[1, 1, 3]" )

   RETURN

STATIC PROCEDURE Ex123()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   x := nd_FromArray( { 1, 4, 9, 16 } )
   ExCheck( "nd_Diff() #1", nd_ToString( nd_Diff( x ) ), "[3, 5, 7]" )
   ExCheck( "nd_Diff() #2", nd_ToString( nd_Diff( x, 2 ) ), "[2, 2]" )

   RETURN

STATIC PROCEDURE Ex124()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   ExCheck( "nd_Median() #1", nd_Median( nd_FromArray( { 3, 1, 4, 1, 5 } ) ), 3 )
   ExCheck( "nd_Median() #2", nd_Median( nd_Range( 1, 4 ) ), 2.5 )

   RETURN

STATIC PROCEDURE Ex125()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   t := nd_Range( 1, 10 )
   ExCheck( "nd_Percentile() #1", nd_Percentile( t, 25 ), 3.25 )
   ExCheck( "nd_Percentile() #2", nd_ToString( nd_Percentile( t, { 25, 50, 75 } ) ), "[3.25, 5.5, 7.75]" )

   RETURN

STATIC PROCEDURE Ex126()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   ExCheck( "nd_Quantile() #1", nd_Quantile( nd_Range( 1, 10 ), 0.5 ), 5.5 )

   RETURN

STATIC PROCEDURE Ex127()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   x := nd_Div( nd_FromArray( { 1, 0, 3 } ), nd_FromArray( { 1, 0, 1 } ) )
   ExCheck( "nd_NanMedian() #1", nd_NanMedian( x ), 2 )

   RETURN

STATIC PROCEDURE Ex128()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   x := nd_Div( nd_FromArray( { 1, 0, 3 } ), nd_FromArray( { 1, 0, 1 } ) )
   ExCheck( "nd_NanPercentile() #1", nd_NanPercentile( x, 50 ), 2 )

   RETURN

STATIC PROCEDURE Ex129()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   x := nd_Div( nd_FromArray( { 1, 0, 3 } ), nd_FromArray( { 1, 0, 1 } ) )
   ExCheck( "nd_NanQuantile() #1", nd_NanQuantile( x, 1 ), 3 )

   RETURN

STATIC PROCEDURE Ex130()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   ExCheck( "nd_Ptp() #1", nd_Ptp( nd_FromArray( { 3, 1, 4 } ) ), 3 )

   RETURN

STATIC PROCEDURE Ex131()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   r := nd_Histogram( nd_FromArray( { 1, 2, 2, 3, 3, 3, 4 } ), 3 )
   ExCheck( "nd_Histogram() #1", nd_ToString( r[ 1 ] ), "[1, 2, 4]" )
   ExCheck( "nd_Histogram() #2", nd_ToString( r[ 2 ] ), "[1, 2, 3, 4]" )

   RETURN

STATIC PROCEDURE Ex132()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   ExCheck( "nd_Digitize() #1", nd_ToString( nd_Digitize( nd_FromArray( { 0.5, 1, 2.5, 4 } ), nd_FromArray( { 1, 2, 3 } ) ) ), "[1, 2, 3, 4]" )

   RETURN

STATIC PROCEDURE Ex133()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   ExCheck( "nd_Bincount() #1", nd_ToString( nd_Bincount( nd_FromArray( { 0, 1, 1, 3 } ) ) ), "[1, 2, 0, 1]" )

   RETURN

STATIC PROCEDURE Ex134()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   x := nd_FromArray( { 1, 2, 3, 4 } )
   ExCheck( "nd_Cov() #1", Round( nd_Cov( x ), 6 ), 1.666667 )
   ExCheck( "nd_Cov() #2", nd_AllClose( nd_Cov( x, nd_Mul( x, 2 ) ), nd_Mul( nd_FromArray( { { 1, 2 }, { 2, 4 } } ), 5 / 3 ) ), .T. )

   RETURN

STATIC PROCEDURE Ex135()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   x := nd_FromArray( { 1, 2, 3, 4 } )
   ExCheck( "nd_Corrcoef() #1", nd_ToString( nd_Corrcoef( x, nd_FromArray( { 4, 3, 2, 1 } ) ) ), "[[1, -1], [-1, 1]]" )

   RETURN

STATIC PROCEDURE Ex136()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   ExCheck( "nd_Average() #1", nd_Average( nd_FromArray( { 1, 2, 3 } ), nd_FromArray( { 3, 1, 0 } ) ), 1.25 )

   RETURN

STATIC PROCEDURE Ex137()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   x := nd_Div( nd_FromArray( { 1, 1, 0 } ), nd_FromArray( { 1, 0, 0 } ) )
   ExCheck( "nd_IsNaN() #1", nd_ToString( nd_IsNaN( x ) ), "[0, 0, 1]" )
   ExCheck( "nd_IsNaN() #2", nd_IsNaN( 5 ), .F. )

   RETURN

STATIC PROCEDURE Ex138()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   x := nd_Div( nd_FromArray( { 1, 1, 0 } ), nd_FromArray( { 1, 0, 0 } ) )
   ExCheck( "nd_IsInf() #1", nd_ToString( nd_IsInf( x ) ), "[0, 1, 0]" )

   RETURN

STATIC PROCEDURE Ex139()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   x := nd_Div( nd_FromArray( { 1, 1, 0 } ), nd_FromArray( { 1, 0, 0 } ) )
   ExCheck( "nd_IsFinite() #1", nd_ToString( nd_IsFinite( x ) ), "[1, 0, 0]" )

   RETURN

STATIC PROCEDURE Ex140()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   x := nd_Div( nd_FromArray( { 1, 1, 0 } ), nd_FromArray( { 1, 0, 0 } ) )
   ExCheck( "nd_NanToNum() #1", nd_ToString( nd_NanToNum( x, -1, 999 ) ), "[1, 999, -1]" )

   RETURN

STATIC PROCEDURE Ex141()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   nd_Seed( 42 )
   a := nd_Rand( 3 )
   nd_Seed( 42 )
   ExCheck( "nd_Seed() #1", nd_ArrayEqual( a, nd_Rand( 3 ) ), .T. )

   RETURN

STATIC PROCEDURE Ex142()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   ExCheck( "nd_Rand() #1", hb_ValToExp( nd_Shape( nd_Rand( { 2, 3 } ) ) ), "{2, 3}" )
   x := nd_Rand( 1000 )
   ExCheck( "nd_Rand() #2", nd_Min( x ) >= 0 .AND. nd_Max( x ) < 1, .T. )

   RETURN

STATIC PROCEDURE Ex143()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   x := nd_Uniform( 10, 20, 1000 )
   ExCheck( "nd_Uniform() #1", nd_Min( x ) >= 10 .AND. nd_Max( x ) < 20, .T. )

   RETURN

STATIC PROCEDURE Ex144()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   x := nd_RandInt( 1, 6, 1000 )
   ExCheck( "nd_RandInt() #1", nd_Min( x ) == 1 .AND. nd_Max( x ) == 6, .T. )

   RETURN

STATIC PROCEDURE Ex145()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   x := nd_RandN( 100000 )
   ExCheck( "nd_RandN() #1", Abs( nd_Mean( x ) ) < 0.02 .AND. Abs( nd_Std( x ) - 1 ) < 0.02, .T. )

   RETURN

STATIC PROCEDURE Ex146()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   x := nd_Normal( 10, 2, 100000 )
   ExCheck( "nd_Normal() #1", Abs( nd_Mean( x ) - 10 ) < 0.05, .T. )

   RETURN

STATIC PROCEDURE Ex147()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   ExCheck( "nd_LogNormal() #1", nd_Min( nd_LogNormal( 0, 1, 1000 ) ) > 0, .T. )

   RETURN

STATIC PROCEDURE Ex148()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   x := nd_Exponential( 3, 100000 )
   ExCheck( "nd_Exponential() #1", Abs( nd_Mean( x ) - 3 ) < 0.1, .T. )

   RETURN

STATIC PROCEDURE Ex149()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   x := nd_Gamma( 2, 3, 100000 )
   ExCheck( "nd_Gamma() #1", Abs( nd_Mean( x ) - 6 ) < 0.15, .T. )

   RETURN

STATIC PROCEDURE Ex150()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   x := nd_Beta( 2, 5, 1000 )
   ExCheck( "nd_Beta() #1", nd_Min( x ) > 0 .AND. nd_Max( x ) < 1, .T. )

   RETURN

STATIC PROCEDURE Ex151()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   x := nd_ChiSquare( 4, 100000 )
   ExCheck( "nd_ChiSquare() #1", Abs( nd_Mean( x ) - 4 ) < 0.1, .T. )

   RETURN

STATIC PROCEDURE Ex152()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   x := nd_Poisson( 3, 100000 )
   ExCheck( "nd_Poisson() #1", Abs( nd_Mean( x ) - 3 ) < 0.05, .T. )

   RETURN

STATIC PROCEDURE Ex153()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   x := nd_Binomial( 10, 0.5, 1000 )
   ExCheck( "nd_Binomial() #1", nd_Min( x ) >= 0 .AND. nd_Max( x ) <= 10, .T. )

   RETURN

STATIC PROCEDURE Ex154()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   ExCheck( "nd_Permutation() #1", nd_ToString( nd_Sort( nd_Permutation( 5 ) ) ), "[1, 2, 3, 4, 5]" )

   RETURN

STATIC PROCEDURE Ex155()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   ExCheck( "nd_Shuffle() #1", nd_ToString( nd_Sort( nd_Shuffle( nd_FromArray( { 5, 1, 5, 2 } ) ) ) ), "[1, 2, 5, 5]" )

   RETURN

STATIC PROCEDURE Ex156()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   ExCheck( "nd_Choice() #1", nd_ToString( nd_Sort( nd_Choice( 5, 5, .F. ) ) ), "[1, 2, 3, 4, 5]" )
   ExCheck( "nd_Choice() #2", nd_ToString( nd_Unique( nd_Choice( nd_FromArray( { 10, 20 } ), 100, NIL, nd_FromArray( { 0, 1 } ) ) ) ), "[20]" )

   RETURN

STATIC PROCEDURE Ex157()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   x := nd_FromText( "a;b" + Chr( 10 ) + "1,5;2" + Chr( 10 ) + "3;" , ";", 1, NIL, ",", @h )
   ExCheck( "nd_FromText() #1", h[ 2 ], "b" )
   ExCheck( "nd_FromText() #2", nd_ToString( x ), "[[1.5, 2], [3, nan]]" )

   RETURN

STATIC PROCEDURE Ex158()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   c := hb_DirTemp() + "hbnumpy_doc.csv"
   nd_SaveTxt( c, nd_FromArray( { { 1, 2 }, { 3, 4 } } ), ";", NIL, { "x", "y" } )
   ExCheck( "nd_LoadTxt() #1", nd_ToString( nd_LoadTxt( c, ";", 1 ) ), "[[1, 2], [3, 4]]" )
   FErase( c )

   RETURN

STATIC PROCEDURE Ex159()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   ExCheck( "nd_ToText() #1", nd_ToText( nd_FromArray( { { 1.5, 2 } } ), ";", ",", { "a", "b" } ) == "a;b" + Chr( 10 ) + "1,5;2" + Chr( 10 ), .T. )

   RETURN

STATIC PROCEDURE Ex160()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   c := hb_DirTemp() + "hbnumpy_doc2.csv"
   ExCheck( "nd_SaveTxt() #1", nd_SaveTxt( c, nd_Range( 1, 3 ) ), .T. )
   FErase( c )

   RETURN

STATIC PROCEDURE Ex161()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   r := nd_FFT( nd_FromArray( { 1, 2, 3, 4 } ) )
   ExCheck( "nd_FFT() #1", nd_ToString( r[ 1 ] ), "[10, -2, -2, -2]" )
   ExCheck( "nd_FFT() #2", nd_ToString( r[ 2 ] ), "[0, 2, 0, -2]" )

   RETURN

STATIC PROCEDURE Ex162()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   x := nd_FromArray( { 1, 2, 3, 4 } )
   r := nd_FFT( x )
   ExCheck( "nd_IFFT() #1", nd_AllClose( nd_IFFT( r[ 1 ], r[ 2 ] )[ 1 ], x ), .T. )

   RETURN

STATIC PROCEDURE Ex163()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   r := nd_RFFT( nd_FromArray( { 1, 2, 3, 4 } ) )
   ExCheck( "nd_RFFT() #1", nd_ToString( r[ 1 ] ), "[10, -2, -2]" )

   RETURN

STATIC PROCEDURE Ex164()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   x := nd_FromArray( { 1, 2, 3, 4, 5 } )
   r := nd_RFFT( x )
   ExCheck( "nd_IRFFT() #1", nd_AllClose( nd_IRFFT( r[ 1 ], r[ 2 ], 5 ), x ), .T. )

   RETURN

STATIC PROCEDURE Ex165()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   r := nd_FFT2( nd_Ones( { 2, 2 } ) )
   ExCheck( "nd_FFT2() #1", nd_ToString( r[ 1 ] ), "[[4, 0], [0, 0]]" )

   RETURN

STATIC PROCEDURE Ex166()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   m := nd_FromArray( { { 1, 2 }, { 3, 4 } } )
   r := nd_FFT2( m )
   ExCheck( "nd_IFFT2() #1", nd_AllClose( nd_IFFT2( r[ 1 ], r[ 2 ] )[ 1 ], m ), .T. )

   RETURN

STATIC PROCEDURE Ex167()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   ExCheck( "nd_FFTFreq() #1", nd_ToString( nd_FFTFreq( 4 ) ), "[0, 0.25, -0.5, -0.25]" )

   RETURN

STATIC PROCEDURE Ex168()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   ExCheck( "nd_RFFTFreq() #1", nd_ToString( nd_RFFTFreq( 100, 0.01 ) ), "[0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, 17, 18, 19, 20, 21, 22, 23, 24, 25, 26, 27, 28, 29, 30, 31, 32, 33, 34, 35, 36, 37, 38, 39, 40, 41, 42, 43, 44, 45, 46, 47, 48, 49, 50]" )

   RETURN

STATIC PROCEDURE Ex169()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   ExCheck( "nd_FFTShift() #1", nd_ToString( nd_FFTShift( nd_Range( 0, 4 ) ) ), "[3, 4, 0, 1, 2]" )

   RETURN

STATIC PROCEDURE Ex170()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   ExCheck( "nd_IFFTShift() #1", nd_ToString( nd_IFFTShift( nd_FromArray( { 3, 4, 0, 1, 2 } ) ) ), "[0, 1, 2, 3, 4]" )

   RETURN

STATIC PROCEDURE Ex171()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   ExCheck( "nd_CAbs() #1", nd_ToString( nd_CAbs( nd_FromArray( { 3 } ), nd_FromArray( { 4 } ) ) ), "[5]" )

   RETURN

STATIC PROCEDURE Ex172()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   ExCheck( "nd_Angle() #1", nd_ToString( nd_Angle( nd_FromArray( { 0 } ), nd_FromArray( { 1 } ) ) ), "[1.570796327]" )

   RETURN

STATIC PROCEDURE Ex173()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   a := nd_FromArray( { 1, 2, 3 } )
   v := nd_FromArray( { 0, 1, 0.5 } )
   ExCheck( "nd_Convolve() #1", nd_ToString( nd_Convolve( a, v ) ), "[0, 1, 2.5, 4, 1.5]" )
   ExCheck( "nd_Convolve() #2", nd_ToString( nd_Convolve( a, v, "same" ) ), "[1, 2.5, 4]" )

   RETURN

STATIC PROCEDURE Ex174()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   a := nd_FromArray( { 1, 2, 3 } )
   v := nd_FromArray( { 0, 1, 0.5 } )
   ExCheck( "nd_Correlate() #1", nd_ToString( nd_Correlate( a, v ) ), "[3.5]" )
   ExCheck( "nd_Correlate() #2", nd_ToString( nd_Correlate( a, v, "full" ) ), "[0.5, 2, 3.5, 3, 0]" )

   RETURN

STATIC PROCEDURE Ex175()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   ExCheck( "nd_PolyVal() #1", nd_PolyVal( { 1, 2, 3 }, 2 ), 11 )
   ExCheck( "nd_PolyVal() #2", nd_ToString( nd_PolyVal( { 1, 0, -1 }, nd_Range( 0, 2 ) ) ), "[-1, 0, 3]" )

   RETURN

STATIC PROCEDURE Ex176()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   x := nd_Range( 0, 9 )
   y := nd_PolyVal( { 2, -3, 1 }, x )
   ExCheck( "nd_PolyFit() #1", nd_AllClose( nd_PolyFit( x, y, 2 ), nd_FromArray( { 2, -3, 1 } ) ), .T. )

   RETURN

STATIC PROCEDURE Ex177()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   r := nd_Roots( { 1, -3, 2 } )
   ExCheck( "nd_Roots() #1", nd_ToString( nd_Sort( r[ 1 ] ) ), "[1, 2]" )
   r := nd_Roots( { 1, 0, 1 } )
   ExCheck( "nd_Roots() #2", nd_ToString( r[ 2 ] ), "[1, -1]" )

   RETURN

STATIC PROCEDURE Ex178()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   ExCheck( "nd_PolyDer() #1", nd_ToString( nd_PolyDer( { 1, 2, 3 } ) ), "[2, 2]" )

   RETURN

STATIC PROCEDURE Ex179()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   ExCheck( "nd_PolyInt() #1", nd_ToString( nd_PolyInt( { 3, 2, 1 } ) ), "[1, 1, 1, 0]" )

   RETURN

STATIC PROCEDURE Ex180()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   ExCheck( "nd_PolyAdd() #1", nd_ToString( nd_PolyAdd( { 1, 2 }, { 1, 1, 1 } ) ), "[1, 2, 3]" )

   RETURN

STATIC PROCEDURE Ex181()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   ExCheck( "nd_PolySub() #1", nd_ToString( nd_PolySub( { 1, 2 }, { 1, 1, 1 } ) ), "[-1, 0, 1]" )

   RETURN

STATIC PROCEDURE Ex182()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   ExCheck( "nd_PolyMul() #1", nd_ToString( nd_PolyMul( { 1, 1 }, { 1, -1 } ) ), "[1, 0, -1]" )

   RETURN

STATIC PROCEDURE Ex183()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   r := nd_PolyDiv( { 1, 2, 3 }, { 1, 1 } )
   ExCheck( "nd_PolyDiv() #1", nd_ToString( r[ 1 ] ), "[1, 1]" )
   ExCheck( "nd_PolyDiv() #2", nd_ToString( r[ 2 ] ), "[2]" )

   RETURN

STATIC PROCEDURE Ex184()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   o := NDArray( { { 1, 2 }, { 3, 4 } } )
   ExCheck( "NDArray() #1", o:Sum(), 10 )
   ExCheck( "NDArray() #2", ( o * 2 + 1 ):ToString(), "[[3, 5], [7, 9]]" )
   ExCheck( "NDArray() #3", o:T:ToString(), "[[1, 3], [2, 4]]" )
   ExCheck( "NDArray() #4", o:MatMul( o ):ToString(), "[[7, 10], [15, 22]]" )
   ExCheck( "NDArray() #5", o[ 2 ][ 1 ], 3 )
   ExCheck( "NDArray() #6", NDArray( { 3, 1, 2 } ):Sort():CumSum():ToString(), "[1, 3, 6]" )
   ExCheck( "NDArray() #7", nd_Sum( o ), 10 )

   RETURN

STATIC PROCEDURE Ex185()
   LOCAL a, b, c, h, l, m, o, r, s, t, v, x, y

   ExCheck( "TNDArray() #1", TNDArray():New( { 1, 2 } ):Size(), 2 )

   RETURN
