--  Operators of formal types

with Ada.Text_IO; use Ada.Text_IO;
procedure Generic_Operators is
   type A is array (Integer range <>) of Integer;
   generic
      type E is private;
      type Arr is array (Integer range <>) of E;
      with function "<" (L, R : E) return Boolean is <>;
   procedure G (X : Arr; I, J : Integer);
   procedure G (X : Arr; I, J : Integer) is
   begin
      Put_Line (Boolean'Image (X (I) < X (J)));
      Put_Line (Boolean'Image (not (X (I) < X (J))));
      if I < 5 and then X (I) < X (J) then Put_Line ("a"); end if;
      if not (X (I) < X (J)) then Put_Line ("b"); end if;
      loop
         exit when not (X (I) < X (J)); Put_Line ("c"); exit;
      end loop;
      loop
         exit when X (I) < X (J); Put_Line ("d"); exit;
      end loop;
   end G;
   procedure G1 is new G (Integer, A);
   procedure G2 is new G (Integer, A, ">");
   Z : A (1 .. 2) := (3, 4);
begin
   G1 (Z, 1, 2);
   G2 (Z, 1, 2);
end Generic_Operators;
