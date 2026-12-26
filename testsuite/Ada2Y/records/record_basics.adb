--  Records: defaults, aggregates, nesting, discriminants, variants

with Ada.Text_IO; use Ada.Text_IO;
procedure Record_Basics is
   type Point is record
      X, Y : Integer := 0;
   end record;

   type Line is record
      From, To : Point;
      Name : String (1 .. 3) := "abc";
   end record;

   subtype Text_Length is Natural range 0 .. 20;
   type Text (Length : Text_Length := 0) is record
      Chars : String (1 .. Length);
   end record;

   type Kind is (Circle, Square, Nothing);
   type Shape (K : Kind := Nothing) is record
      At_Point : Point;
      case K is
         when Circle => Radius : Positive := 1;
         when Square => Side : Positive := 2;
         when Nothing => null;
      end case;
   end record;

   function Area (S : Shape) return Integer is
     (case S.K is
         when Circle => 3 * S.Radius ** 2,
         when Square => S.Side ** 2,
         when Nothing => 0);

   procedure Move (P : in out Point; By : Point) is
   begin
      P := (P.X + By.X, P.Y + By.Y);
   end Move;

   P : Point;
   L : Line := (To => (3, 4), others => <>);
   T : Text;
   Hello : constant Text := (5, "hello");
   S : Shape;
   Small : Shape (Square);
   Shapes : array (1 .. 3) of Shape :=
     ((Circle, (1, 1), 2), (Square, (0, 0), 5), others => <>);
begin
   P.X := 5;
   Move (P, (Y => 2, X => 1));
   Move (L.To, P);
   Put_Line (P.X'Image & P.Y'Image & L.To.X'Image & L.To.Y'Image & " "
             & L.Name & L.From.X'Image);
   L := (P, L.From, "xyz");
   Put_Line (Boolean'Image (L.From = P) & " " & Boolean'Image (L.To = P));
   T := Hello;
   Put_Line (T.Chars & T.Length'Image);
   T := (Length => 2, Chars => "ab");
   Put_Line (T.Chars & T.Length'Image & " " & T'Constrained'Image);
   for X of Shapes loop
      Put (Area (X)'Image);
   end loop;
   New_Line;
   S := Shapes (1);
   S.Radius := 10;
   Put_Line (S.K'Image & Area (S)'Image);
   S := (K => Nothing, At_Point => P);
   Put_Line (S.K'Image & Area (S)'Image & Area (Small)'Image);
   begin
      Small := Shapes (1);
      Put_Line ("not reached");
   exception
      when Constraint_Error => Put_Line ("not a square");
   end;
end Record_Basics;
