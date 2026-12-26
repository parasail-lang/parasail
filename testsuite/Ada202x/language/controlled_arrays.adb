--  Initialization and finalization of array components

with Ada.Text_IO; use Ada.Text_IO;
with Ada.Finalization; use Ada.Finalization;
procedure Controlled_Arrays is
   package P is
      type G is new Limited_Controlled with record N : Integer := 0; end record;
      overriding procedure Initialize (X : in out G);
      overriding procedure Finalize (X : in out G);
      type C is new Controlled with record N : Integer := 0; end record;
      overriding procedure Initialize (X : in out C);
      overriding procedure Adjust (X : in out C);
      overriding procedure Finalize (X : in out C);
   end P;
   package body P is
      K : Integer := 0;
      procedure Initialize (X : in out G) is begin K := K + 1; X.N := K; Put_Line ("init" & X.N'Image); end;
      procedure Finalize (X : in out G) is begin Put_Line ("fin" & X.N'Image); end;
      procedure Initialize (X : in out C) is begin K := K + 1; X.N := K; Put_Line ("cinit" & X.N'Image); end;
      procedure Adjust (X : in out C) is begin Put_Line ("cadj" & X.N'Image); end;
      procedure Finalize (X : in out C) is begin Put_Line ("cfin" & X.N'Image); end;
   end P;
   type L is array (Positive range <>) of P.G;
   type LC is array (Positive range <>) of P.C;
   type Box is record A : L (1 .. 1); end record;
   type Box2 is record A : LC (1 .. 2); end record;
begin
   declare X : L (1 .. 2); begin Put_Line ("a"); end;
   declare X : Box; begin Put_Line ("b"); end;
   declare X : LC (1 .. 2); begin Put_Line ("c"); end;
   declare X : Box2; begin Put_Line ("d"); end;
end Controlled_Arrays;
