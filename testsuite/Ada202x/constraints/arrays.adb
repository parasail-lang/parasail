with Report; use Report;
procedure Arrays is
   type A is array (Integer range <>) of Integer; subtype A3 is A (1 .. 3); subtype B3 is A (5 .. 7);
   type M is array (1 .. 6) of A3; type P is new A; subtype P3 is P (2 .. 4);
   X : A3 := (1, 2, 3); Y : B3 := (4, 5, 6); W : A (1 .. 9) := (others => 0); Z : P3; S : String (1 .. 5) := "abcde";
   procedure Show (V : A) is begin Comment (Integer'Image (V'First) & Integer'Image (V'Last) & Integer'Image (V (V'First))); end Show;
begin
   Show (A3 (Y)); Show (B3 (X)); Show (A (Y)); Z := P3 (X); Show (A (Z)); Show (A3'(X));
   begin Show (A3'(Y)); Comment ("WRONG 1"); exception when Constraint_Error => Comment ("ok 1"); end;
   begin Show (A3 (W)); Comment ("WRONG 2"); exception when Constraint_Error => Comment ("ok 2"); end;
   W (2 .. 6) (3 .. 4) := (8, 9); W (2 .. 6) (5) := 7; Show (W (3 .. 5));
   begin W (1 .. 3) := (1, 2); Comment ("WRONG 3"); exception when Constraint_Error => Comment ("ok 3"); end;
   S (2 .. 3) := "XY"; Comment (S); Comment (Integer'Image (2 ** Ident_Int (5)));
   begin Comment (Integer'Image (Integer'Last * Ident_Int (2))); Comment ("WRONG 4"); exception when Constraint_Error => Comment ("ok 4"); end;
   begin Comment (Integer'Image (-Integer'Last - Ident_Int (2))); Comment ("WRONG 5"); exception when Constraint_Error => Comment ("ok 5"); end;
   begin Comment (Integer'Image (10 ** Ident_Int (30))); Comment ("WRONG 6"); exception when Constraint_Error => Comment ("ok 6"); end;
   begin Comment (Boolean'Image (Boolean'Value ("maybe"))); Comment ("WRONG 7"); exception when Constraint_Error => Comment ("ok 7"); end;
end Arrays;
