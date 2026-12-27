with Ada.Text_IO; use Ada.Text_IO;
procedure Static_Modular is
   type B is mod 2**6;
   subtype Single is B range 1 .. 20;
   subtype Treble is B with Static_Predicate => Treble in 3 | 6 | 9 | 60;
   subtype Score is B with Static_Predicate => Score in Single | Treble | 25 | 50;
   subtype One is Score range 24 .. 25;
   procedure Show (X : B) is begin Put (X'Image); end Show;
begin
   for X in Treble loop Show (X); end loop; New_Line;
   for X in Score loop Show (X); end loop; New_Line;
   for X in One loop Show (X); end loop; New_Line;
   for X in reverse Score range 10 .. 30 loop Show (X); end loop; New_Line;
end Static_Modular;
