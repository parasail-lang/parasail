with Report; use Report;
procedure Scalars is
   type Small is range 1 .. 10;
   subtype Tiny is Small range 2 .. 5;
   subtype Idx is Integer range 1 .. 5;
   type Color is (Red, Green, Blue, White);
   subtype Warm is Color range Red .. Green;
   type Byte is mod 256;
   subtype Low is Byte range 0 .. 10;
   type Rec is record C : Idx := 1; D : Warm := Red; end record;
   type Arr is array (Idx) of Tiny;
   type Mat is array (1 .. 2, 1 .. 3) of Idx;
   type Uns is array (Integer range <>) of Integer;
   subtype U3 is Uns (1 .. 3);
   N : Integer := Ident_Int (20);
   S : Small := 3;
   T : Tiny := 2;
   I : Idx := 1;
   W : Warm := Red;
   L : Low := 0;
   R : Rec;
   A : Arr := (others => 2);
   M : Mat := (others => (others => 1));
   V : U3 := (1, 2, 3);
   P : Positive := 1;
   function F (X : Integer) return Idx is begin return X; end F;
   procedure G (X : Idx) is
   begin Comment ("WRONG in G");
   exception when Constraint_Error => Comment ("WRONG handler G"); end G;
   procedure H (X : U3) is begin Comment ("WRONG in H"); end H;
   procedure T1 (K : Integer) is
   begin
      case K is
         when 1 => S := Small (N);
         when 2 => T := S + 5;
         when 3 => I := N;
         when 4 => W := Color'Val (Ident_Int (3));
         when 5 => L := Low (N);
         when 6 => R.C := N;
         when 7 => R.D := Blue;
         when 8 => A (2) := 9;
         when 9 => M (1, 2) := N;
         when 10 => I := F (N);
         when 11 => G (N);
         when 12 => declare X : Idx := N; begin Comment ("WRONG D"); end;
         when 13 => P := N - 20;
         when 14 => I := Idx'(N);
         when 15 => N := Idx (N);
         when 16 => H ((1, 2, 3, 4));
         when 17 => V := (1, 2);
         when 18 => V (1 .. 2) := (1, 2, 3);
         when 19 => V := V (2 .. 3) & 5 & 6;
         when 20 => M (3, 1) := 1;
         when 21 => W := Warm'Succ (Green);
         when 22 => W := Color'Succ (White);
         when 23 => S := Small'Value ("77");
         when 24 => A (Ident_Int (6)) := 3;
         when 25 => W := Color'Val (Ident_Int (9));
         when 26 => N := V (Ident_Int (4));
         when 27 => A := (1, 2, 3, 4, 5);
         when 28 => R := (C => 9, D => Red);
         when others => null;
      end case;
      Comment ("WRONG" & Integer'Image (K));
   exception
      when Constraint_Error => Comment ("ok" & Integer'Image (K));
   end T1;
begin
   for J in 1 .. 28 loop T1 (J); end loop;
   T := S + 1;  S := T; I := 5; V := (4, 5, 6); W := Green; P := I;
   Comment ("good" & Integer'Image (V (3)));
end Scalars;
