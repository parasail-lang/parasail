--  Ada.Containers.Indefinite_Holders, RM A.18.18
with Ada.Text_IO; use Ada.Text_IO;
with Ada.Containers.Indefinite_Holders;
with Ada.Containers.Vectors;
with Ada.Streams.Stream_IO;
procedure Holders is
   package Text is new Ada.Containers.Indefinite_Holders (String);
   use Text;
   type Shape is tagged record
      Size : Integer;
   end record;
   type Circle is new Shape with record
      Color : Character;
   end record;
   package Shapes is new Ada.Containers.Indefinite_Holders (Shape'Class);
   package Lists is new Ada.Containers.Vectors (Positive, Text.Holder);

   procedure Show (Name : String; H : Holder) is
   begin
      Put_Line (Name & ": "
        & (if H.Is_Empty then "empty" else """" & H.Element & """"));
   end Show;

   procedure Show_Item (S : String) is
   begin
      Put_Line (S'Length'Image & " " & S);
   end Show_Item;

   procedure Change (S : in out String) is
   begin
      S (S'First) := 'J';
   end Change;

   A, B : Holder;
begin
   Show ("A", A);
   A := To_Holder ("hello");
   B := A;
   Show ("B", B);
   Put_Line (Boolean'Image (A = B));
   B.Replace_Element ("good morning");
   Show ("A", A);
   Show ("B", B);
   Put_Line (Boolean'Image (A = B) & Boolean'Image (A = Empty_Holder));
   A.Query_Element (Show_Item'Access);
   A.Update_Element (Change'Access);
   Show ("A", A);
   A.Reference (2 .. 3) := "EL";
   Put_Line (A.Constant_Reference);
   A.Replace_Element (A.Element & "!");
   Show ("A", A);
   Swap (A, B);
   Show ("A", A);
   Move (A, B);
   Show ("A", A);
   Show ("B", B);
   B := Copy (A);
   A.Clear;
   Show ("A", A);
   Show ("B", B);
   A.Assign (B);
   Show ("A", A);

   --  Errors
   B.Clear;
   begin
      Put_Line (B.Element);
   exception
      when Constraint_Error => Put_Line ("Constraint_Error");
   end;
   declare
      R : constant Constant_Reference_Type := A.Constant_Reference;
   begin
      A.Clear;
      Put_Line ("no exception " & R.Element.all);
   exception
      when Program_Error => Put_Line ("Program_Error");
   end;
   A.Clear;
   Show ("A", A);

   --  Class-wide elements, and holders in another container
   declare
      S : Shapes.Holder := Shapes.To_Holder (Circle'(5, 'r'));
      L : Lists.Vector;
   begin
      Put_Line (Boolean'Image (S.Element in Circle)
        & S.Constant_Reference.Size'Image);
      S.Replace_Element (Shape'(Size => 6));
      Put_Line (Boolean'Image (S.Element in Circle) & S.Element.Size'Image);
      L.Append (To_Holder ("one"));
      L.Append (Empty_Holder);
      L.Append (To_Holder ("three"));
      for H of L loop
         Show ("list", H);
      end loop;
   end;

   --  Streams
   declare
      use Ada.Streams.Stream_IO;
      F : Ada.Streams.Stream_IO.File_Type;
   begin
      A := To_Holder ("in a file");
      B := To_Holder ("old");
      Create (F, Out_File);
      Holder'Write (Stream (F), A);
      Holder'Output (Stream (F), Empty_Holder);
      Reset (F, In_File);
      Holder'Read (Stream (F), B);
      Show ("B", B);
      B := Holder'Input (Stream (F));
      Show ("B", B);
      Close (F);
   end;
end Holders;
