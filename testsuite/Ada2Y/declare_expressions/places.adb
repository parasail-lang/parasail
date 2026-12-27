with Ada.Text_IO; use Ada.Text_IO;
with Ada.Strings.Unbounded; use Ada.Strings.Unbounded;
--  Declare expressions in all the places where an expression can be
procedure Places is
   type Table is array (Positive range <>) of Integer;
   T : Table (1 .. 4) := (1, 2, 3, 4);
   B : Boolean := T (1) = 1;
   N : Integer;
   U : Unbounded_String;
   type Shape is tagged record S : Integer := 1; end record;
   type Sq is new Shape with record Q : Integer := 2; end record;
   function Next return Integer is begin T (1) := T (1) + 1; return T (1); end Next;
   Glob : constant Integer := (declare X : constant Integer := T (2) * 7; begin X + 1);
   type Rec is record
      A : Integer := (declare Z : constant Integer := Next; begin Z * 100);
      C : Integer := (declare Z : Integer renames T (3); begin Z);
   end record;
   R1, R2 : Rec;
   generic
      type E is private;
      with function Img (X : E) return String;
   function Twice (X : E) return String;
   function Twice (X : E) return String is
     (declare S : constant String := Img (X); begin S & "/" & S);
   function Int_Twice is new Twice (Integer, Integer'Image);
   procedure Show (S : Shape'Class) is
   begin
      Put_Line ((declare Is_Sq : constant Boolean := S in Sq'Class;
                 begin (if Is_Sq then "square" else "shape")));
   end Show;
   procedure Pr (X : Integer) with Pre => (declare Y : constant Integer := X * 2; begin Y > 0 and then Y < 100);
   procedure Pr (X : Integer) is begin Put_Line ("Pr" & X'Image); end Pr;
   Six  : Integer renames Integer'(2 * 3);
   Call : Integer renames Next;
begin
   T := (if B then (1 => 5, others => 6) else (others => 0));
   Put_Line (T (1)'Image & T (4)'Image);
   T := (declare K : constant Integer := 9; begin (1 | 2 => K, others => K + 1));
   Put_Line (T (1)'Image & T (4)'Image);
   U := (declare A : constant Unbounded_String := To_Unbounded_String ("ab");
                 C : constant Unbounded_String := A & "c";
         begin C & A);
   Put_Line (To_String (U) & Length (U)'Image);
   Put_Line (Glob'Image & R1.A'Image & R1.C'Image & R2.A'Image);
   Put_Line (Int_Twice (42));
   Show (Shape'(S => 1)); Show (Sq'(1, 2));
   Pr (4);
   begin Pr (51); exception when others => Put_Line ("Pre failed"); end;
   for I in 1 .. 2 loop
      N := (declare
               V : constant Table := (for J in 1 .. I => J * 10);
               W : constant array (1 .. 2) of Integer := (I, I + 1);
               X : constant String (1 .. 3) := "xyz";
               Y : constant Table (1 .. 2) := (others => I);
            begin V'Length + V (V'Last) + W (2) + Y (1) + X'Length);
      Put_Line (N'Image);
   end loop;
   while (declare Z : constant Integer := Next; begin Z < 12) loop
      Put (".");
   end loop;
   Put_Line (Six'Image & Call'Image);
   case (declare Z : constant Integer := T (2); begin Z mod 4) is
      when 1 => Put_Line ("one");
      when others => Put_Line ("other");
   end case;
   return;
end Places;
