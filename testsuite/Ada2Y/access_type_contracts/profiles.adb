with Ada.Assertions; use Ada.Assertions;
with Ada.Text_IO; use Ada.Text_IO;
--  The names and defaults are those of the type.  'Old, 'Result, a null
--  value, the order of the checks, and profiles without parameters.
procedure Profiles is
   Calls : Natural := 0;

   type Updater is access procedure
     (Value : in out Integer; By : Integer := 2)
     with Pre => By > 0 and Value > 0, Post => Value > Value'Old;
   type Mapper is access function (Arg : Integer) return Integer
     with Pre => Arg /= 0, Post => Mapper'Result > Arg;
   type Action is access procedure with Post => Calls < 3;
   type Source is access function return String
     with Post => Source'Result'Length > 2;

   procedure Add (V : in out Integer; Amount : Integer := 5)
     with Post => V < 100 is
   begin
      Calls := Calls + 1;
      V := V + Amount mod 10;
   end Add;

   function Double (N : Integer) return Integer is (2 * N);

   procedure Count is
   begin
      Calls := Calls + 1;
   end Count;

   Name : String := "abcdef";
   function Prefix return String is (Name (1 .. Calls));

   U : Updater;
   M : Mapper := Double'Access;
   A : constant Action := Count'Access;
   S : constant Source := Prefix'Access;
   V : Integer := 1;
begin
   begin
      U (V, 0);
   exception
      when Constraint_Error => Put_Line ("null");
   end;
   U := Add'Access;
   U (V);
   U (By => 3, Value => V);
   Put_Line (V'Image & Calls'Image);
   begin
      U (V, 0);
   exception
      when Assertion_Error => Put_Line ("Pre" & Calls'Image);
   end;
   begin
      U (V, 10);
   exception
      when Assertion_Error => Put_Line ("Post" & Calls'Image);
   end;
   V := 97;
   begin
      U (V, 5);
   exception
      when Assertion_Error => Put_Line ("Post of Add" & Calls'Image);
   end;
   Put_Line (Integer'Image (M (3) + M.all (Arg => 4)));
   begin
      V := M (-1);
   exception
      when Assertion_Error => Put_Line ("Mapper'Result");
   end;
   Calls := 1;
   A.all;
   Put_Line (Calls'Image);
   begin
      Put_Line (S.all);
   exception
      when Assertion_Error => Put_Line ("Source'Result");
   end;
   begin
      A.all;
   exception
      when Assertion_Error => Put_Line ("Action" & Calls'Image);
   end;
   Put_Line (S.all);
end Profiles;
