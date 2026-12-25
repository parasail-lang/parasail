with Report; use Report;
procedure Predefined is
   type Arr is array (1 .. 5) of Integer;
   type Rec is record X : Integer := 3; end record;
   A : Arr := (1, 2, 3, 4, 5);
   X : Integer := Ident_Int (0);
   procedure T (N : Integer) is
   begin
      case N is
         when 1 => X := 5 / X;
         when 2 => X := A (Ident_Int (7));
         when 3 => A (Ident_Int (0)) := 3;
         when 5 => X := Integer'Last; X := X + Ident_Int (1);
         when 6 => X := 5 mod Ident_Int (0);
         when 7 => X := 2 ** Ident_Int (-1);
         when others => raise Program_Error;
      end case;
      Comment ("WRONG " & Integer'Image (N) & Integer'Image (X));
   exception
      when Constraint_Error => Comment ("CE ok" & Integer'Image (N)); X := 0;
      when Program_Error => Comment ("PE " & Integer'Image (N)); X := 0;
   end T;
begin
   for I in 1 .. 9 loop T (I); end loop;
end Predefined;
