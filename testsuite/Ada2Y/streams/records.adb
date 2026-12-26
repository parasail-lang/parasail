--  Stream attributes of records, arrays and types with discriminants

with Ada.Text_IO; use Ada.Text_IO;
with Memory_Streams; use Memory_Streams;
procedure Records is
   type Color is (Red, Green, Blue);
   type Point is record X, Y : Integer; C : Color; end record;
   type Vec is array (Positive range <>) of Point;
   type Named (Len : Natural) is record
      Name : String (1 .. Len);
      Where : Point;
   end record;
   type Shape (Round : Boolean := True) is record
      case Round is
         when True  => Radius : Integer;
         when False => W, H : Integer;
      end case;
   end record;
   S : aliased Memory_Stream (1000);
   P : Point := (1, 2, Blue); Q : Point;
   Sh : Shape := (False, 3, 4); Sh2 : Shape;
begin
   Point'Write (S'Access, P);
   Point'Read (S'Access, Q);
   Put_Line (Q.X'Image & Q.Y'Image & " " & Q.C'Image);
   Shape'Write (S'Access, Sh);
   Shape'Read (S'Access, Sh2);
   Put_Line (Sh2.Round'Image & Sh2.H'Image);
   String'Output (S'Access, "some text");
   Put_Line (String'Input (S'Access));
   Vec'Output (S'Access, (3 => P, 4 => (7, 8, Red)));
   declare
      V : constant Vec := Vec'Input (S'Access);
   begin
      Put_Line (V'First'Image & V'Last'Image & V (4).Y'Image & V (3).C'Image);
   end;
   Named'Output (S'Access, (3, "abc", P));
   declare
      N : constant Named := Named'Input (S'Access);
   begin
      Put_Line (N.Len'Image & N.Name & N.Where.Y'Image);
   end;
   Shape'Output (S'Access, Sh);
   Put_Line (Shape'Input (S'Access).W'Image);
end Records;
