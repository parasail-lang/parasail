--  Sizes of class-wide objects.  They depend on the implementation, so this
--  only compares them.

with Ada.Text_IO; use Ada.Text_IO;
with System.Storage_Elements;
procedure Class_Sizes is
   use type System.Storage_Elements.Storage_Count;

   package Shapes is
      type Root is tagged record
         A : Integer := 1;
      end record;

      type Named is interface;
      type Hidden is new Root with private;

      type Text (N : Natural) is new Root with record
         S : String (1 .. N) := (others => 't');
      end record;

      function Make (N : Natural) return Root'Class;
   private
      type Hidden is new Root with record
         S : String (1 .. 400) := (others => 'h');
      end record;
   end Shapes;

   package body Shapes is
      function Make (N : Natural) return Root'Class is
      begin
         Put_Line ("Make" & N'Image);
         if N = 0 then
            return Root'(A => 1);
         else
            return Text'(N => N, A => 1, S => (1 .. N => 'm'));
         end if;
      end Make;
   end Shapes;
   use Shapes;

   type Child is new Root and Named with record
      B, C : Integer := 2;
   end record;

   type Pointer is access Root'Class;

   generic
      type T (<>) is private;
   function Size_Of (X : T) return Natural;

   function Size_Of (X : T) return Natural is (X'Size);

   function Size_Of_Root is new Size_Of (Root'Class);
   function Size_Of_Named is new Size_Of (Named'Class);

   Max : constant System.Storage_Elements.Storage_Count := 400;

   procedure Check (What : String; Condition : Boolean) is
   begin
      Put_Line (What & (if Condition then ": yes" else ": NO"));
   end Check;

   function Size (X : Root'Class) return Natural is (X'Size);
   function Is_Too_Large (X : Root'Class) return Boolean is
     (X'Size > Max * 8);

   R : Root;
   C : Child;
   H : Hidden;
   T4 : Text (4);
   T400 : Text (400);
   P : constant Pointer := new Child'(C);
   V : constant Root'Class := H;
begin
   Check ("a child is larger", Size (C) > Size (R));
   Check ("a private extension", Size (H) > 400 * 8);
   Check ("a discriminant", Size (T400) > Size (T4) + 390 * 8);
   Check ("an interface", Size_Of_Named (C) >= 2 * Integer'Size);
   Check ("a generic unit",
          Size_Of_Root (H) >= 400 * 8 and Size_Of_Root (R) < 400 * 8);
   Check ("an access value", P.all'Size > R'Size);
   Check ("a constant", V'Size > 400 * 8);
   Check ("a function result", Make (1000)'Size > 1000 * 8);
   Check ("another one", Make (0)'Size < 1000 * 8);
   Check ("a universal integer", Is_Too_Large (H) and not Is_Too_Large (C));
end Class_Sizes;
