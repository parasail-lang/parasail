--  User-defined indexing and iteration

with Ada.Text_IO; use Ada.Text_IO;
with Ada.Iterator_Interfaces;

procedure Own_Container is

   package Rings is
      type Ring is tagged private
        with Constant_Indexing => Get,
             Default_Iterator  => Iterate,
             Iterator_Element  => Integer;

      type Position is private;
      function Has_Element (P : Position) return Boolean;
      package Iterators is
        new Ada.Iterator_Interfaces (Position, Has_Element);

      procedure Add (R : in out Ring; Value : Integer);
      function Get (R : Ring; P : Position) return Integer;
      function Get (R : Ring; N : Positive) return Integer;
      function Iterate (R : Ring) return Iterators.Forward_Iterator'Class;

   private
      Size : constant := 5;
      type Data_Array is array (1 .. Size) of Integer;
      type Position is record
         N, Last : Natural := 0;
      end record;
      type Ring is tagged record
         Data : Data_Array := (others => 0);
         Used : Natural := 0;
      end record;
      type Iterator is new Iterators.Forward_Iterator with record
         Last : Natural;
      end record;
      overriding function First (I : Iterator) return Position;
      overriding function Next
        (I : Iterator; P : Position) return Position;
   end Rings;

   package body Rings is
      function Has_Element (P : Position) return Boolean is
        (P.N in 1 .. P.Last);

      procedure Add (R : in out Ring; Value : Integer) is
      begin
         R.Data (R.Used mod Size + 1) := Value;
         R.Used := R.Used + 1;
      end Add;

      function Get (R : Ring; P : Position) return Integer is
        (R.Data (P.N));
      function Get (R : Ring; N : Positive) return Integer is
        (R.Data (N));
      function Iterate (R : Ring) return Iterators.Forward_Iterator'Class is
        (Iterator'(Last => Integer'Min (R.Used, Size)));
      function First (I : Iterator) return Position is ((1, I.Last));
      function Next (I : Iterator; P : Position) return Position is
        ((P.N + 1, P.Last));
   end Rings;

   R : Rings.Ring;

begin
   for I in 1 .. 7 loop
      R.Add (I * I);
   end loop;
   Put_Line (Integer'Image (R (2)) & Integer'Image (R (5)));
   for Value of R loop
      Put (Integer'Image (Value));
   end loop;
   New_Line;
   for P in R.Iterate loop
      Put (Integer'Image (R (P) + 1));
   end loop;
   New_Line;
end Own_Container;
