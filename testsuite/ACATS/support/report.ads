--  Report, for the regression tests of the strict Ada support.
--
--  This has the specification required by the ACATS, and the body prints the
--  same but for the date and time.  The ACATS runner uses the Report of the
--  ACATS itself.

package Report is

   subtype File_Num is Integer range 1 .. 5;

   procedure Test (Name : String; Descr : String);
   --  Must be called first.  Gives the name and purpose of the test.

   procedure Failed (Descr : String);
   procedure Not_Applicable (Descr : String);
   procedure Special_Action (Descr : String);
   procedure Comment (Descr : String);

   procedure Result;
   --  Must be called last.  Says whether the test passed.

   --  The next six return their parameter, in a way that a compiler is not
   --  expected to work out.

   function Ident_Int (X : Integer) return Integer;
   function Ident_Char (X : Character) return Character;
   function Ident_Wide_Char (X : Wide_Character) return Wide_Character;
   function Ident_Bool (X : Boolean) return Boolean;
   function Ident_Str (X : String) return String;
   function Ident_Wide_Str (X : Wide_String) return Wide_String;

   function Equal (X, Y : Integer) return Boolean;
   --  A recursive "="

   function Legal_File_Name (X : File_Num := 1; Nam : String := "")
     return String;
   --  A file name made from the name of the test, or from Nam

   function Time_Stamp return String;

end Report;
