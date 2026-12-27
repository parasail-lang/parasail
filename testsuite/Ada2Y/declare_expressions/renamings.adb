with Ada.Text_IO; use Ada.Text_IO;
--  Renamings of objects and of values, in declare expressions and elsewhere,
--  and scopes within iterated components
procedure Renamings is
   type Point is record
      X, Y : Integer;
   end record;
   type Point_Access is access Point;
   type List is array (1 .. 3) of Integer;

   Num_Calls : Natural := 0;

   function Make return Point is
   begin
      Num_Calls := Num_Calls + 1;
      return (X => 1, Y => 2);
   end Make;
   function Allocate return Point_Access is (new Point'(5, 6));
   function Fill (N : Integer) return String is (1 .. N => 'x');

   function After (S : String; Index : Positive) return String is
      Tail : String renames S (Index + 1 .. S'Last);
   begin
      return Tail & ".";
   end After;

   function Swapped (S : String; Index : Positive) return String is
     (declare
         Head : String renames S (S'First .. Index - 1);
         Tail : String renames S (Index + 1 .. S'Last);
      begin Tail & "," & Head);

   S     : constant String := "abcd";
   V     : String := "abcd";
   Slice renames S (2 .. 3);
   Text  renames Fill (3);
   Four  : Integer renames Integer'(4);
   First : Character renames Fill (2) (1);
   Y     : Integer renames Make.Y;
   Pt    : Point renames Make;
   Ch    : Character renames V (2);
   Deref : Integer renames Allocate.all.X;
   Real  : constant Float := 3.0;
   Three : Integer renames Integer (Real);
   A     : List;
begin
   V (2) := 'z';
   Put_Line (Slice & Text & Four'Image & First & Y'Image & Pt.X'Image & Ch
             & Deref'Image & Three'Image & Num_Calls'Image);
   Put_Line (Pt.Y'Image & Num_Calls'Image);
   Put_Line (After ("abc", 1) & Swapped ("Lovelace Ada", 9));
   Put_Line ((declare
                 Middle : String renames V (2 .. 3);
              begin Middle & Middle'First'Image));
   A := (for I in 1 .. 3 =>
           (declare X : constant Integer := I * 2; begin X + 1));
   Put_Line (A (1)'Image & A (2)'Image & A (3)'Image);
   A := (for I in 1 .. 3 => (if I > 1 then I * 5 else 0));
   Put_Line (A (1)'Image & A (2)'Image & A (3)'Image);
   A := (for I in 1 .. 3 =>
           (if (for some J in 1 .. 2 =>
                  (declare K renames J; begin K = I)) then I * 5 else 0));
   Put_Line (A (1)'Image & A (2)'Image & A (3)'Image);
   A := (for I in 1 .. 3 =>
           (case I is when 1 | 3 => A (I), when others => A'Length));
   Put_Line (A (1)'Image & A (2)'Image & A (3)'Image);
end Renamings;
