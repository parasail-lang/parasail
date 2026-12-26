--  Tagged types: dispatching calls, conversions and membership tests

with Ada.Text_IO; use Ada.Text_IO;
with Shapes;      use Shapes;

procedure Dispatching is

   procedure Move_Twice (S : in out Shape'Class) is
   begin
      S.Move (1, 2);
      Move (S, 10, 20);
   end Move_Twice;

   procedure Classify (S : Shape'Class) is
   begin
      if S in Square then
         Put_Line ("a square");
      elsif S in Rectangle'Class then
         Put_Line ("some rectangle of width"
                   & Integer'Image (Integer (Rectangle (S).Width)));
      else
         Put_Line ("something else");
      end if;
   end Classify;

   C : Circle := (X => 1, Y => 1, Radius => 2.0);
   R : Rectangle := (0, 0, 3.0, 4.0);
   Q : Square := Make_Square (5.0);

begin
   Move_Twice (C);
   Move_Twice (R);
   Move_Twice (Q);
   C.Describe;
   Describe (R);
   Q.Describe;
   Classify (C);
   Classify (R);
   Classify (Q);
end Dispatching;
