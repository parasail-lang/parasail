--  Package Standard: types, subtypes, arrays, slices and strings

with Report; use Report;
procedure Types is
   subtype Small is Integer range 3 .. 7;
   type Color is (Red, Green, Blue, White);
   subtype Primary is Color range Red .. Blue;
   type Vec is array (1 .. 3) of Integer;
   type Mat is array (1 .. 2, 1 .. 3) of Integer;
   type By_Color is array (Color) of Integer;
   type Open is array (Positive range <>) of Integer;
   subtype Open4 is Open (2 .. 5);
   type Rec is record
      V : Vec;
      N : Integer := 9;
      S : String (1 .. 3) := "abc";
   end record;
   type New_Int is new Integer range 1 .. 10;
   X : Small := 5;
   V : Vec;
   W : Vec := (1, 2, 3);
   M : Mat := ((1, 2, 3), (4, 5, 6));
   M2 : Mat := (others => (others => 7));
   B : By_Color := (Red => 1, Blue | White => 4, others => 0);
   O : Open4 := (others => 1);
   P : Open := (8, 9);
   R : Rec;
   A : array (Primary) of Integer := (others => 2);
   T : String (3 .. 7) := "hello";
   N : New_Int := 4;
   Sum : Integer := 0;
begin
   Test ("TYPES", "Try package Standard");
   Comment ("Small" & Integer'Image (Small'First) & Integer'Image (Small'Last));
   Comment ("Primary " & Color'Image (Primary'Last));
   if X in Small and 2 not in Small and X in 1 | 5 then
      Comment ("in ok");
   end if;
   for I in Small loop Sum := Sum + I; end loop;
   Comment ("sum" & Integer'Image (Sum));
   for C in Primary loop Comment (Color'Image (C)); end loop;
   for I in V'Range loop V (I) := I * I; end loop;
   Comment ("V" & Integer'Image (V (3)) & Integer'Image (V'Length));
   Comment ("W" & Integer'Image (W (2)));
   Comment ("M" & Integer'Image (M (2, 1)) & Integer'Image (M'Last (2)) & Integer'Image (Mat'Last (2)));
   M (1, 2) := 20;
   Comment ("M" & Integer'Image (M (1, 2)) & Integer'Image (M2 (2, 3)));
   Comment ("B" & Integer'Image (B (Blue)) & Integer'Image (B (Green)));
   Comment ("O" & Integer'Image (O'First) & Integer'Image (O'Last) & Integer'Image (O (5)));
   Comment ("P" & Integer'Image (P'First) & Integer'Image (P'Last));
   R.V (2) := 6;
   Comment ("R" & Integer'Image (R.V (2)) & Integer'Image (R.N) & R.S);
   Comment ("A" & Integer'Image (A'Length));
   Comment ("T" & Integer'Image (T'First) & T (4 .. 5));
   T (3 .. 4) := "XY";
   Comment (T);
   T := "world";
   Comment (Integer'Image (T'First) & T);
   Comment ("N" & Integer'Image (Integer (N) + 1) & New_Int'Image (New_Int'Last));
   Comment ("F" & Integer'Image (Integer (2.6)) & Integer'Image (Integer (Float (X) * 1.5)));
   if P = (8, 9) and P /= (8, 9, 10) then Comment ("eq ok"); end if;
   Comment ("val" & Integer'Image (Integer'Value (" 12") + Color'Pos (Blue)));
   declare
      Q : Open := (3 => 5, 4 => 6, 5 => 7);
      E : String (1 .. 0);
      C : Character := 'c';
   begin
      Comment ("Q" & Integer'Image (Q'First) & Integer'Image (Q (4 .. 5) (5)));
      Comment ("ab" & C & 'd' & C & "ef" & E);
      if "abc" < "abd" and "ab" < "abc" and not ("b" < "abc") and C > 'a' then
         Comment ("order ok");
      end if;
      Comment (Character'Image (Character'Succ (C)) &
               Integer'Image (Character'Pos (C)) &
               Boolean'Image (Boolean'Val (1)) &
               Boolean'Image (Boolean'Value ("false")));
   end;
   Result;
end Types;
