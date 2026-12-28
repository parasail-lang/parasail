with Ada.Text_IO; use Ada.Text_IO;
procedure Unknown is
   --  Aspects that are not known are ignored, with a warning
   type Count is range 0 .. 100 with Volatyle;          --  a misspelling
   type Point is record
      X : Integer with Bogus;
   end record with Size => 128, Bogus => 1;

   function Twice (N : Integer) return Integer is (2 * N)
     with Bogus => "abc", Prre => N > 0;

   procedure Show (N : Integer) with Pre => N > 0, Bogus => (1, 2);
   procedure Show (N : Integer) is
   begin
      Put_Line (N'Image);
   end Show;

   function Next (N : Integer) return Integer is
   begin
      return Result : Integer := N + 1 with Bogus do
         null;
      end return;
   end Next;

   generic
      type Item is private with Bogus;
   package Holder with Bogus is
      procedure Nothing (X : Item) is null with Bogus;
   end Holder;
   package Integers is new Holder (Integer) with Bogus;

   C : Count := 3 with Atomic, Bogus;
begin
   Show (Twice (4));
   Show (Next (4));
   Integers.Nothing (3);
   C := C + 1;
   Put_Line (C'Image);
end Unknown;
