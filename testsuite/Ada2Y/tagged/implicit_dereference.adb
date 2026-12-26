--  Object.Operation, where the object is an access value

with Ada.Text_IO; use Ada.Text_IO;
procedure R4x is
   package P is
      type A is tagged record N : Integer := 0; end record;
      procedure Inc (X : in out A);
      type B is new A with null record;
      overriding procedure Inc (X : in out B);
   end P;
   package body P is
      procedure Inc (X : in out A) is begin X.N := X.N + 1; end Inc;
      procedure Inc (X : in out B) is begin X.N := X.N + 10; end Inc;
   end P;
   use P;
   type Acc is access A'Class;
   type L is array (1 .. 2) of Acc;
   Z : constant L := (new A, new B);
   C : constant Acc := new B;
   procedure Do_It (X : Acc) is begin X.Inc; Put_Line (X.N'Image); end Do_It;
begin
   C.Inc; Put_Line (C.N'Image);
   Do_It (C);
   Z (1).Inc; Put_Line (Z (1).N'Image);
   for X of Z loop Inc (X.all); X.N := X.N + 100; end loop;
   Put_Line (Z (2).N'Image);
   for X of Z loop X.all.Inc; end loop;
   for X of Z loop X.Inc; end loop;
   Put_Line (Z (2).N'Image);
end R4x;
