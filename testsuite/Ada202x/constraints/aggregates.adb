with Report; use Report;
procedure Aggregates is
   subtype S is Integer range 1 .. 50; N : Integer := Ident_Int (77);
   type Er is record W : S; end record; type Cr is array (1 .. 1) of Er; type Rr is record Q : Er; end record; type C2 is array (1 .. 1, 1 .. 1) of Er;
begin
   begin declare X : Cr := (1 => (W => N)); begin Comment ("WRONG 1"); end; exception when Constraint_Error => Comment ("ok 1"); end;
   begin declare X : Rr := (Q => (W => N)); begin Comment ("WRONG 2"); end; exception when Constraint_Error => Comment ("ok 2"); end;
   begin declare X : Cr := (1 => Er'(W => N)); begin Comment ("WRONG 3"); end; exception when Constraint_Error => Comment ("ok 3"); end;
   begin declare X : Er := (W => N); begin Comment ("WRONG 4"); end; exception when Constraint_Error => Comment ("ok 4"); end;
   begin declare X : Er; begin X := (W => N); Comment ("WRONG 5"); end; exception when Constraint_Error => Comment ("ok 5"); end;
   begin declare X : Cr; begin X := (1 => (W => N)); Comment ("WRONG 6"); end; exception when Constraint_Error => Comment ("ok 6"); end;
   begin declare X : Cr := (1 => (W => N - 70)); begin Comment ("ok 7" & Integer'Image (X (1).W)); end; end;
end Aggregates;
