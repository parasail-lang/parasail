with Report; use Report;
procedure Division is
   Z : Integer := Ident_Int (0); X : Integer; F : Float := 0.0;
begin
   begin X := 5 / Z; Comment ("WRONG 1"); exception when Constraint_Error => Comment ("ok 1"); when others => Comment ("WRONG 1o"); end;
   begin X := 5 rem Z; Comment ("WRONG 2"); exception when Constraint_Error => Comment ("ok 2"); when others => Comment ("WRONG 2o"); end;
   begin X := 5 mod Z; Comment ("WRONG 3"); exception when Constraint_Error => Comment ("ok 3"); when others => Comment ("WRONG 3o"); end;
   begin X := 5 / 0; Comment ("WRONG 4"); exception when Constraint_Error => Comment ("ok 4"); when others => Comment ("WRONG 4o"); end;
   begin X := 5 rem (3 - 3); Comment ("WRONG 5"); exception when Constraint_Error => Comment ("ok 5"); when others => Comment ("WRONG 5o"); end;
   begin if 0 = 1 / 0 then Comment ("WRONG 6"); end if; exception when Constraint_Error => Comment ("ok 6"); when others => Comment ("WRONG 6o"); end;
end Division;
