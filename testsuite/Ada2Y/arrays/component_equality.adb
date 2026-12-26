--  "=" of an array uses the "=" of the component type, not one that has an
--  operand of another type

with Ada.Text_IO; use Ada.Text_IO;
with Ada.Finalization;
procedure Component_Equality is
   package P is
      type T is private;
      function Make (N : Integer) return T;
      function "=" (L, R : T) return Boolean;
      function "=" (L : T; R : Integer) return Boolean;
      type C is private;
      function "=" (L, R : C) return Boolean;
   private
      type T is record N : Integer := 0; S : String (1 .. 2) := "ab"; end record;
      type C is new Ada.Finalization.Controlled with record N : Integer := 0; end record;
   end P;
   package body P is
      function Make (N : Integer) return T is ((N, "xy"));
      function "=" (L, R : T) return Boolean is begin Put ("="); return L.N = R.N; end "=";
      function "=" (L : T; R : Integer) return Boolean is (L.N = R);
      function "=" (L, R : C) return Boolean is begin Put ("c"); return L.N = R.N; end "=";
   end P;
   use P;
   type Ua is array (1 .. 2) of T;
   type Uc is array (1 .. 2) of C;
   A, B : Ua := (Make (1), Make (2));
   D, E : Uc;
begin
   Put_Line (Boolean'Image (A = B));
   Put_Line (Boolean'Image (D = E));
end Component_Equality;
