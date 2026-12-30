--  Dispatching functions whose result is of another type of the same package
with Ada.Text_IO; use Ada.Text_IO;
procedure Dispatching_Results is

   package Shapes is
      type Shape is tagged record Size : Integer := 5; end record;
      type Label is record Number : Integer := 0; end record;
      type Mark is private;
      function Name (S : Shape) return Label is ((Number => S.Size + 3));
      function Marked (S : Shape) return Mark;
      function Value (M : Mark) return Integer;
      function Value (S : Shape; M : Mark) return Integer;
   private
      type Mark is record First, Second : Integer := 0; end record;
      function Marked (S : Shape) return Mark is ((S.Size, S.Size + 1));
      function Value (M : Mark) return Integer is (M.First * M.Second);
      function Value (S : Shape; M : Mark) return Integer is
        (S.Size + M.Second);
   end Shapes;
   use Shapes;

   package Squares is
      type Square is new Shape with null record;
      overriding function Name (S : Square) return Label is
        ((Number => S.Size ** 2));
   end Squares;
   use Squares;

   procedure Show (S : Shape'Class) is
      First  : constant Label := S.Name;
      Second : Label := Name (S);
      M      : constant Mark := S.Marked;
   begin
      Put (S.Name.Number'Image & First.Number'Image & Second.Number'Image);
      Second := (Number => 0);
      Second := S.Name;
      Put (Second.Number'Image);
      Put_Line (Value (M)'Image & Value (S.Marked)'Image & S.Value (M)'Image
                & S.Value (S.Marked)'Image);
   end Show;

begin
   Show (Shape'(Size => 5));
   Show (Square'(Size => 5));
end Dispatching_Results;
