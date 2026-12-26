--  Small slips: a missing ";", "is", ")" and "then", "=" for ":=", and ";"
--  where "is" should be.  Each is reported once, and the rest of the program
--  is still checked: see the wrong name near the end.
with Ada.Text_IO; use Ada.Text_IO
procedure Missing_Punctuation is
   Total : Natural := 0;

   function Square (X : Integer) return Integer;
   begin
      return X * X;
   end Square;

   procedure Add (N : Natural)
      Next : Natural;
   begin
      Next = Total + Square (N);
      if Next > 100
         Put_Line ("large");
      end if;
      Total := Next;
   end Add;
begin
   for I in 1 .. 5 loop
      Add (I;
   end loop;
   Put_Line ("Total" & Natural'Image (Total);
   Totl := 0;
end Missing_Punctuation;
