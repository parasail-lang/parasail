--  Redispatching: A'Class (X), where X is a parameter of the specific type A

with Ada.Text_IO; use Ada.Text_IO;
procedure S6 is
   package P is
      type A is tagged record N : Integer := 4; end record;
      function H (X : A) return Integer is (X.N);
      procedure G (X : A);
      procedure K (X : in out A);
      procedure M (X : A'Class);
      type B is new A with null record;
      overriding function H (X : B) return Integer is (X.N + 100);
   end P;
   package body P is
      procedure M (X : A'Class) is begin Put (H (X)'Image); end;
      procedure G (X : A) is begin Put (H (A'Class (X))'Image); M (X); M (A'Class (X)); end;
      procedure K (X : in out A) is begin Put (H (A'Class (X))'Image); M (X); M (A'Class (X)); New_Line; end;
   end P;
   Y1 : P.B := (N => 3);
begin
   P.G (Y1); P.K (Y1);
end S6;
