--  Report, for running the ACATS with the Ada202x interpreter.
--
--  This is version 0.  It uses Univ_String and Univ_Character where the
--  official Report has String and Character, because there is no package
--  Standard yet.  Ident_Wide_Char, Ident_Wide_Str, Legal_File_Name and
--  Time_Stamp are missing for the same reason.  Once there is a String,
--  replace this with the official specification.

package Report is

   procedure Test (Name : Univ_String; Descr : Univ_String);
   --  Must be called first.  Gives the name and purpose of the test.

   procedure Failed (Descr : Univ_String);
   procedure Not_Applicable (Descr : Univ_String);
   procedure Special_Action (Descr : Univ_String);
   procedure Comment (Descr : Univ_String);

   procedure Result;
   --  Must be called last.  Says whether the test passed.

   --  The rest return their parameter, in a way that a compiler is not
   --  expected to work out.

   function Ident_Int (X : Integer) return Integer;
   function Ident_Char (X : Univ_Character) return Univ_Character;
   function Ident_Bool (X : Boolean) return Boolean;
   function Ident_Str (X : Univ_String) return Univ_String;

   function Equal (X, Y : Integer) return Boolean;
   --  A recursive "="

end Report;
