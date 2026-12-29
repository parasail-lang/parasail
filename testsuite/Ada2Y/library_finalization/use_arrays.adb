--  Arrays of controlled components whose types are declared in a library
--  package are adjusted and finalized.
with Ada.Text_IO; use Ada.Text_IO;
with Arrays_Of_Controlled; use Arrays_Of_Controlled;
procedure Use_Arrays is
   function Make (N : Positive) return Vector is
   begin
      return X : Vector (1 .. N) do
         for I in X'Range loop
            X (I).Id := I;
         end loop;
      end return;
   end Make;

   procedure Show (V : Vector) is
   begin
      Put_Line ("length" & V'Length'Image);
   end Show;
begin
   declare
      A : Vector := Make (2);
      B : Vector := A;
   begin
      Put_Line ("change");
      B (1).Id := 7;
      Put_Line ("end of block");
   end;
   Put_Line ("parameter");
   Show (Make (2));
   Put_Line ("fixed bounds");
   declare
      P : Pair;
   begin
      P (1).Id := 1;
      P (2).Id := 2;
   end;
   Put_Line ("component");
   declare
      H : Holder;
   begin
      H.V (2).Id := 2;
   end;
   Put_Line ("nested");
   declare
      M : Matrix;
   begin
      M (2) (1).Id := 21;
   end;
end Use_Arrays;
