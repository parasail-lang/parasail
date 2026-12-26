--  Allocators in aggregates and as initial values

with Ada.Text_IO; use Ada.Text_IO;
procedure Allocators is
   type P is access Integer;
   type Arr is array (Integer range <>) of P;
   subtype AS is Arr (1 .. 2);
   A : AS := (others => new Integer'(2));
   B : Arr (1 .. 3) := (others => new Integer'(3));
   C : AS := AS'(others => new Integer'(4));
   type PA is access Arr;
   D : PA := new Arr'(1 .. 3 => new Integer'(5));
   type N is new P;
   E : N := new Integer'(6);
   type Des is record X : Integer; end record;
   type DA is access Des;
   type DN is new DA;
   F : DN := new Des'(X => 7);
   type T is array (1 .. 2) of Integer;
   G : T := (1, 2);
begin
   A (1).all := 9;
   Put_Line (A (2).all'Image & B (3).all'Image & C (1).all'Image & D (3).all'Image & E.all'Image & F.X'Image);
   if (1, 2) in T then Put_Line ("in"); end if;
end Allocators;
