--  Attributes that are functions, as generic actual parameters and renamed

with Ada.Text_IO; use Ada.Text_IO;
procedure S1 is
   type Day is (Mon, Tue);
   generic type T is private; with function Img (X : T) return String;
   procedure Show (X : T);
   procedure Show (X : T) is begin Put_Line (Img (X)); end Show;
   generic type T is private; with function Nxt (X : T) return T;
   function Nx (X : T) return T;
   function Nx (X : T) return T is (Nxt (X));
   procedure A is new Show (Day, Day'Image);
   function B is new Nx (Day, Day'Succ);
   function C is new Nx (Integer, Integer'Pred);
   function D (X : Integer) return Integer renames Integer'Succ;
   function E (S : String) return Day renames Day'Value;
begin
   A (Mon); Put_Line (D (5)'Image); Put_Line (E ("tue")'Image); 
   Put_Line (C (5)'Image);
   Put_Line (B (Mon)'Image); 
end S1;
