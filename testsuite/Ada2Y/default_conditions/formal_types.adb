--  Formal types with a condition.  GNAT does not support this.
with Ada.Text_IO; use Ada.Text_IO;
with Ada.Assertions; use Ada.Assertions;
procedure Formal_Types is
   function Show (Name : String) return Boolean is
   begin
      Put (Name & ";");
      return True;
   end Show;

   package Marks is
      type Mark is tagged private
        with Default_Initial_Condition => Is_Low (Mark);
      function Is_Low (M : Mark) return Boolean;
      function Value (M : Mark) return Integer;
   private
      type Mark is tagged record
         N : Integer := 3;
      end record;
   end Marks;
   package body Marks is
      function Is_Low (M : Mark) return Boolean is (Show ("Is_Low"));
      function Value (M : Mark) return Integer is (M.N);
   end Marks;

   generic
      type Element is private
        with Default_Initial_Condition => Is_Allowed (Name);
      Name : String;
      with function Is_Allowed (Name : String) return Boolean;
   package Boxes is
      type Pair is record
         Left, Right : Element;
      end record;
      procedure Run;
   end Boxes;
   package body Boxes is
      procedure Run is
      begin
         declare X : Element; begin Put_Line (" Element"); end;
         declare X : Pair; begin Put_Line (" Pair"); end;
         declare
            type Copy is new Element;
            X : Copy;
         begin
            Put_Line (" Copy");
         end;
      end Run;
   end Boxes;

   generic
      type Kind is new Marks.Mark with private
        with Default_Initial_Condition => Value (Kind) <= Limit;
      Limit : Integer;
   procedure Use_Mark;
   procedure Use_Mark is
      X : Kind;
   begin
      Put_Line (" Kind" & Value (X)'Image);
   end Use_Mark;

   type High is new Marks.Mark with null record;

   package Characters is new Boxes (Character, "Character", Show);
   package Mark_Boxes is new Boxes (Marks.Mark, "Mark", Show);
   procedure Use_3 is new Use_Mark (Marks.Mark, 3);
   procedure Use_High is new Use_Mark (High, 3);
   procedure Use_2 is new Use_Mark (Marks.Mark, 2);
begin
   Characters.Run;
   Mark_Boxes.Run;
   Use_3;
   Use_High;
   Use_2;
   Put_Line ("wrong");
exception
   when Assertion_Error => Put_Line (" Assertion_Error");
end Formal_Types;
