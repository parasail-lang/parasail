--  The expressions of Pre'Class and Post'Class also apply to operations that
--  override the operation.  They then use the functions of the new type.
--  The names in them denote the same as where the aspect is given.
with Ada.Assertions;
with Ada.Text_IO; use Ada.Text_IO;
with Counters;
procedure Inherited_Expressions is
   package Local is
      Limit    : constant Integer := -1;
      Is_Small : constant Boolean := False;

      type Double is new Counters.Counter with record
         Mistake : Integer := 0;
      end record;

      overriding function Weight (C : Double) return Integer is (2);
      overriding function Zero return Double is (Value | Mistake => 0);

      --  The names of the parameters differ.
      overriding procedure Add (Quiet : in out Double; Level : Integer)
        with Pre  => Level /= 13,
             Post => Quiet.Value /= 26;

      overriding function Total
        (Item : Double; More : Integer := 1) return Integer;

      --  A weaker precondition
      type Large is new Counters.Counter with null record;

      overriding procedure Add (C : in out Large; By : Integer)
        with Pre'Class  => By = 1000,
             Post'Class => C.Value /= 44;
   end Local;

   package body Local is
      overriding procedure Add (Quiet : in out Double; Level : Integer) is
      begin
         Quiet.Value := Quiet.Value + 2 * Level + Quiet.Mistake;
      end Add;

      overriding function Total
        (Item : Double; More : Integer := 1) return Integer is
        (Item.Value);

      overriding procedure Add (C : in out Large; By : Integer) is
      begin
         C.Value := C.Value + By;
      end Add;
   end Local;

   generic
      type Item is new Counters.Counter with private;
   procedure Test (Name : String; Start : Item; By : Integer);

   procedure Test (Name : String; Start : Item; By : Integer) is
      It : Item := Start;
   begin
      It.Add (By);
      Put_Line (Name & By'Image & " gives" & It.Value'Image);
   exception
      when Ada.Assertions.Assertion_Error =>
         Put_Line (Name & By'Image & " fails");
   end Test;

   procedure Test_Counter is new Test (Counters.Counter);
   procedure Test_Double is new Test (Local.Double);
   procedure Test_Large is new Test (Local.Large);

   D : Local.Double;
begin
   Test_Counter ("counter", (Value => 1), 4);
   Test_Counter ("counter", (Value => 1), 49);
   Test_Counter ("counter", (Value => 1), 50);
   Test_Counter ("counter", (Value => 1), 7);
   Test_Double ("double", (Value => 1, Mistake => 0), 4);
   Test_Double ("double", (Value => 1, Mistake => 1), 4);
   Test_Double ("double", (Value => 1, Mistake => 0), 24);
   Test_Double ("double", (Value => 1, Mistake => 0), 25);
   Test_Double ("double", (Value => 1, Mistake => 0), 13);
   Test_Double ("double", (Value => 18, Mistake => 0), 4);
   Test_Double ("double", (Value => 1, Mistake => 0), 7);
   Test_Large ("large", (Value => 1), 49);
   Test_Large ("large", (Value => 1), 50);
   Test_Large ("large", (Value => 1), 1000);
   Test_Large ("large", (Value => 40), 4);
   D.Value := 5;
   Put_Line (D.Total'Image);
   Put_Line (Local.Total (D, 2)'Image);
   begin
      Put_Line (D.Total (3)'Image);
   exception
      when Ada.Assertions.Assertion_Error =>
         Put_Line ("Total fails");
   end;
end Inherited_Expressions;
