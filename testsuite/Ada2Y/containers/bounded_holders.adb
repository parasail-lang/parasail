--  Ada.Containers.Bounded_Indefinite_Holders (RM A.18.32).  Sizes depend on
--  the implementation, so elements are much smaller or larger than the
--  maximum.

with Ada.Containers.Bounded_Indefinite_Holders;
with Ada.Containers.Vectors;
with Ada.Streams.Stream_IO;
with Ada.Text_IO; use Ada.Text_IO;
procedure Bounded_Holders is

   type Shape is tagged record
      Size : Integer := 0;
   end record;
   type Circle is new Shape with record
      Color : Character := ' ';
   end record;
   type Poster is new Shape with record
      Text : String (1 .. 2000) := (others => '*');
   end record;

   package Shape_Holders is new Ada.Containers.Bounded_Indefinite_Holders
     (Shape'Class, Max_Element_Size_In_Storage_Elements => 200);
   use Shape_Holders;

   package String_Holders is new Ada.Containers.Bounded_Indefinite_Holders
     (String, 100);

   type Options (Length : Natural) is record
      Name : String (1 .. Length) := (others => 'o');
      On   : Boolean := True;
   end record;
   package Option_Holders is new Ada.Containers.Bounded_Indefinite_Holders
     (Options, 100);

   package Lists is new Ada.Containers.Vectors
     (Positive, Shape_Holders.Holder);

   procedure Show (What : String; H : Shape_Holders.Holder) is
   begin
      if H.Is_Empty then
         Put_Line (What & ": empty");
      else
         Put_Line
           (What & (if H.Element in Circle then ": circle" else ": shape")
            & Integer'Image (H.Element.Size));
      end if;
   end Show;

   procedure Hold (Text : String) is
      H : String_Holders.Holder;
   begin
      H.Replace_Element (Text);
      Put_Line (H.Element & H.Element'Length'Image);
   exception
      when Program_Error =>
         Put_Line ("too large:" & Text'Length'Image & ' '
           & H.Is_Empty'Image);
   end Hold;

   procedure Hold_Options (Length : Natural) is
      H : constant Option_Holders.Holder :=
        Option_Holders.To_Holder ((Length => Length, others => <>));
   begin
      Put_Line ("options" & H.Element.Name'Length'Image);
   exception
      when others => Put_Line ("wrong place");
   end Hold_Options;

   A, B : Shape_Holders.Holder;
begin
   Hold ("");
   Hold ("123");
   Hold ("1234567890");
   Hold ((1 .. 201 => '-'));
   Hold ((1 .. 1000 => 'x'));

   Hold_Options (4);
   begin
      Hold_Options (4000);
   exception
      when Program_Error => Put_Line ("options too large");
   end;

   --  Class-wide elements: the size of the object, not of the root type
   A := To_Holder (Circle'(5, 'r'));
   Show ("A", A);
   begin
      A.Replace_Element (Poster'(Size => 7, others => <>));
      Put_Line ("no exception");
   exception
      when Program_Error => Put_Line ("the poster is too large");
   end;
   Show ("A still", A);
   begin
      B := To_Holder (Poster'(Size => 7, others => <>));
      Put_Line ("no exception");
   exception
      when Program_Error => Put_Line ("the poster is too large");
   end;
   Show ("B", B);

   --  The other operations are those of Indefinite_Holders
   B.Assign (A);
   Put_Line (Boolean'Image (A = B));
   B.Reference.Size := 6;
   Put_Line (Boolean'Image (A = B));
   Swap (A, B);
   Show ("A", A);
   Move (Target => A, Source => B);
   Show ("A", A);
   Show ("B", B);
   declare
      Ref : constant Constant_Reference_Type := A.Constant_Reference;
   begin
      A.Clear;
      Put_Line ("no exception" & Ref.Size'Image);
   exception
      when Program_Error =>
         Put_Line ("tampering");
   end;

   declare
      L : Lists.Vector;
   begin
      L.Append (A);
      L.Append (Empty_Holder);
      L.Append (Copy (A));
      for H of L loop
         Show ("list", H);
      end loop;
   end;

   declare
      use Ada.Streams.Stream_IO;
      F : Ada.Streams.Stream_IO.File_Type;
      H : String_Holders.Holder;
   begin
      Create (F, Out_File);
      String_Holders.Holder'Write
        (Stream (F), String_Holders.To_Holder ("in a file"));
      Reset (F, In_File);
      String_Holders.Holder'Read (Stream (F), H);
      Put_Line (H.Element);
      Close (F);
   end;
end Bounded_Holders;
