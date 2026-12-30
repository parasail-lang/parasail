--  A function result of the class of an interface that is converted to the
--  class of one of its progenitors is finalized once
with Ada.Containers.Vectors;
with Ada.Finalization;
with Ada.Text_IO; use Ada.Text_IO;
procedure Convert_Result is

   Alive : Integer := 0;
   --  The number of controlled objects

   package Shapes is
      type Named is limited interface;
      function Name (X : Named) return String is abstract;
      type Drawn is limited interface and Named;
      type Moved is limited interface and Named;
      type Both is limited interface and Drawn and Moved;

      type Counter is new Ada.Finalization.Limited_Controlled with record
         Is_Used : Boolean := False;
      end record;
      overriding procedure Initialize (X : in out Counter);
      overriding procedure Finalize (X : in out Counter);

      type Circle is limited new Both with record
         Count  : Counter;
         Radius : Integer := 0;
      end record;
      overriding function Name (X : Circle) return String is
        ("circle" & X.Radius'Image);

      function New_Shape (Radius : Integer) return Both'Class;

      type Value is interface;
      function Size (X : Value) return Integer is abstract;
      type Large is interface and Value;
      type Small is interface and Value;
      type Mixed is interface and Large and Small;

      type Copies is new Ada.Finalization.Controlled with null record;
      overriding procedure Initialize (X : in out Copies);
      overriding procedure Adjust (X : in out Copies);
      overriding procedure Finalize (X : in out Copies);

      type Number is new Mixed with record
         Count : Copies;
         N     : Integer := 0;
      end record;
      overriding function Size (X : Number) return Integer is (X.N);
      function New_Value (N : Integer) return Mixed'Class;
   end Shapes;

   package body Shapes is
      overriding procedure Initialize (X : in out Counter) is
      begin
         X.Is_Used := True;
         Alive := Alive + 1;
      end Initialize;

      overriding procedure Finalize (X : in out Counter) is
      begin
         if X.Is_Used then
            Alive := Alive - 1;
         end if;
      end Finalize;

      function New_Shape (Radius : Integer) return Both'Class is
      begin
         return Result : Circle do
            Result.Radius := Radius;
         end return;
      end New_Shape;

      overriding procedure Initialize (X : in out Copies) is
      begin
         Alive := Alive + 1;
      end Initialize;

      overriding procedure Adjust (X : in out Copies) is
      begin
         Alive := Alive + 1;
      end Adjust;

      overriding procedure Finalize (X : in out Copies) is
      begin
         Alive := Alive - 1;
      end Finalize;

      function New_Value (N : Integer) return Mixed'Class is
      begin
         return Result : Number do
            Result.N := N;
         end return;
      end New_Value;
   end Shapes;
   use Shapes;

   function To_Drawn (Radius : Integer) return Drawn'Class is
     (New_Shape (Radius));
   function To_Moved (Radius : Integer) return Moved'Class is
     (New_Shape (Radius));
   function To_Named (Radius : Integer) return Named'Class is
   begin
      return To_Moved (Radius);
   end To_Named;
   function To_Small (N : Integer) return Small'Class is (New_Value (N));
   function To_Value (N : Integer) return Value'Class is (To_Small (N));

   procedure Show (X : Moved'Class) is
   begin
      Put_Line (X.Name & Alive'Image);
   end Show;

   procedure Show_Size (X : Small'Class) is
   begin
      Put_Line (X.Size'Image);
   end Show_Size;

   package Vectors is new Ada.Containers.Vectors (Positive, Integer);
   use Vectors.Vector_Iterator_Interfaces;

   List : Vectors.Vector := [1, 2, 3];

   function All_Of_Them return Reversible_Iterator'Class is (List.Iterate);

begin
   declare
      X : Drawn'Class := To_Drawn (1);
      Y : Moved'Class := To_Moved (2);
      Z : Named'Class := To_Named (3);
      M : Moved'Class := New_Shape (4);
   begin
      Put_Line (X.Name & Y.Name & Z.Name & M.Name & Alive'Image);
   end;
   Put_Line ("After objects:" & Alive'Image);

   Show (To_Moved (5));
   Show (New_Shape (6));
   Put_Line ("After calls:" & Alive'Image);

   declare
      X : Small'Class := To_Small (1);
      Y : Value'Class := To_Value (2);
      Z : Small'Class := New_Value (3);
   begin
      Put_Line (X.Size'Image & Y.Size'Image & Z.Size'Image & Alive'Image);
      Z := New_Value (4);
      X := To_Small (5);
      Put_Line (X.Size'Image & Y.Size'Image & Z.Size'Image & Alive'Image);
   end;
   Show_Size (To_Small (6));
   Show_Size (New_Value (7));
   Put_Line ("After values:" & Alive'Image);

   for C in All_Of_Them loop
      Put (Vectors.Element (C)'Image);
   end loop;
   for C in reverse All_Of_Them loop
      Put (Vectors.Element (C)'Image);
   end loop;
   New_Line;
   declare
      Iterator : Reversible_Iterator'Class := List.Iterate;
   begin
      Put_Line (Vectors.Element (Iterator.Last)'Image);
   end;
   List.Append (4);  --  The list is not busy anymore
   Put_Line (List.Last_Element'Image);
end Convert_Result;
