--  Renamings and formal subprograms within a subprogram, for subprograms that
--  use the variables of a library package
package Counter is
   Calls : Natural := 0;
   generic
      with procedure Change (By : Integer);
   package Op is
      procedure Do_Change (By : Integer);
   end Op;
   procedure Add (Amount : Integer);
   function Get return Integer;
   package Inner is
      Total : Integer := 100;
      procedure Add_Total (Amount : Integer);
   end Inner;
end Counter;

package body Counter is
   package body Op is
      procedure Do_Change (By : Integer) is
      begin
         Change (By);
      end Do_Change;
   end Op;
   procedure Add (Amount : Integer) is
   begin
      Calls := Calls + Amount;
   end Add;
   function Get return Integer is (Calls);
   package body Inner is
      procedure Add_Total (Amount : Integer) is
      begin
         Total := Total + Amount;
      end Add_Total;
   end Inner;
end Counter;

generic
package Gen_Counter is
   Calls : Natural := 0;
   procedure Add (Amount : Integer);
end Gen_Counter;

package body Gen_Counter is
   procedure Add (Amount : Integer) is
   begin
      Calls := Calls + Amount;
   end Add;
end Gen_Counter;

with Gen_Counter;
package First_Counter is new Gen_Counter;

with Gen_Counter;
package Second_Counter is new Gen_Counter;

with Counter; with First_Counter; with Second_Counter;
with Ada.Text_IO; use Ada.Text_IO;
procedure Library_Subprograms is
   type Proc is access procedure (N : Integer);

   generic
      with procedure Change (By : Integer);
   procedure Twice (By : Integer);
   procedure Twice (By : Integer) is
   begin
      Change (By);
      declare
         procedure Local (N : Integer) renames Change;
      begin
         Local (By);
      end;
   end Twice;

   procedure Plus (N : Integer) renames Counter.Add;
   procedure Plus_Again (N : Integer) renames Plus;
   procedure Plus_1 (N : Integer) renames First_Counter.Add;
   procedure Plus_2 (N : Integer) renames Second_Counter.Add;
   package I is new Counter.Op (Counter.Add);
   package J is new Counter.Op (Plus_Again);
   procedure Twice_Add is new Twice (Counter.Add);
   procedure Twice_1 is new Twice (First_Counter.Add);
   procedure Twice_2 is new Twice (Plus_2);
   procedure Twice_Total is new Twice (Counter.Inner.Add_Total);
   procedure Nested is
      procedure Deeper is
      begin
         Plus_Again (10);
         Twice_2 (5);
      end Deeper;
   begin
      Deeper;
   end Nested;
   P : Proc := Plus'Access;
begin
   Plus (1);          Put_Line (Counter.Get'Image);
   Plus_Again (2);    Put_Line (Counter.Get'Image);
   I.Do_Change (3);   Put_Line (Counter.Get'Image);
   J.Do_Change (4);   Put_Line (Counter.Get'Image);
   Twice_Add (5);     Put_Line (Counter.Get'Image);
   Nested;            Put_Line (Counter.Get'Image);
   P (100);           Put_Line (Counter.Get'Image);
   Plus_1 (1); Twice_1 (2); Plus_2 (50); Twice_Total (7);
   Put_Line (First_Counter.Calls'Image & Second_Counter.Calls'Image
             & Counter.Inner.Total'Image);
end Library_Subprograms;
