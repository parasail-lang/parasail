with Ada.Text_IO; use Ada.Text_IO;
with Ada.Finalization;
--  Delta aggregates for tagged, class-wide and controlled types
procedure Tagged_Types is
   package Shapes is
      type Shape is tagged record X, Y : Integer := 0; end record;
      function Name (S : Shape) return String is ("shape");
      type Circle is new Shape with record Radius : Integer := 1; end record;
      overriding function Name (C : Circle) return String is ("circle");
      function Shifted (S : Shape'Class; By : Integer) return Shape'Class is
        (S with delta X => S.X + By);

      type Handle is new Ada.Finalization.Controlled with record
         Id : Integer := 0;
      end record;
      overriding procedure Adjust (H : in out Handle);
      overriding procedure Finalize (H : in out Handle);
      Live : Integer := 0;
      function Make (Id : Integer) return Handle;
   end Shapes;
   package body Shapes is
      overriding procedure Adjust (H : in out Handle) is
      begin
         if H.Id > 0 then Live := Live + 1; end if;
      end Adjust;
      overriding procedure Finalize (H : in out Handle) is
      begin
         if H.Id > 0 then Live := Live - 1; end if;
         H.Id := 0;
      end Finalize;
      function Make (Id : Integer) return Handle is
      begin
         Live := Live + 1;
         return (Ada.Finalization.Controlled with Id => Id);
      end Make;
   end Shapes;
   use Shapes;

   type Pair is record
      Count : Integer := 0;
      Left, Right : Handle;
   end record;
   type Handles is array (1 .. 3) of Handle;

   procedure Show (S : Shape'Class) is
   begin
      Put_Line (S.Name & S.X'Image & S.Y'Image
                & (if S in Circle then Circle (S).Radius'Image else ""));
   end Show;

   C : Circle := (1, 2, 3);
begin
   C := (C with delta Radius => 5, Y => 6);
   Show (C);
   Show (Shifted (C, 10));
   Show (Shape'(Shape (C) with delta Y => 0));
   declare
      A : constant Pair := (1, Make (1), Make (2));
      B : Pair := (A with delta Count => 2);
      H : Handles := (Make (3), Make (4), Make (5));
   begin
      Put_Line (B.Count'Image & B.Left.Id'Image & B.Right.Id'Image
                & Live'Image);
      B := (B with delta Right => Make (6));
      Put_Line (B.Count'Image & B.Left.Id'Image & B.Right.Id'Image
                & Live'Image);
      H := (H with delta 1 .. 2 => Make (7));
      Put_Line (H (1).Id'Image & H (2).Id'Image & H (3).Id'Image & Live'Image);
      if Pair'(A with delta Count => 5).Left.Id = 1 then
         Put_Line (Live'Image);
      end if;
   end;
   Put_Line ("end" & Live'Image);
end Tagged_Types;
