--  Rules for enumeration representation clauses (RM 13.4)
procedure Errors is

   type E_1 is (A, B, C);
   for E_1 use (1, 5, 9);                                           -- OK.
   type E_2 is (A, B, C);
   for E_2 use (C => 9, A => 1, B => 5);                            -- OK.

   type E_3 is (A, B, C);
   for E_3 use (1, 9, 5);                                           -- ERROR:
   type E_4 is (A, B, C);
   for E_4 use (1, 5, 5);                                           -- ERROR:
   type E_5 is (A, B, C);
   for E_5 use (A => 1, B => 5);                                    -- ERROR:
   type E_6 is (A, B, C);
   for E_6 use (A => 1, B => 5, B => 6, C => 7);                    -- ERROR:
   type E_7 is (A, B, C);
   for E_7 use (1, 2, 3, 4);                                        -- ERROR:

   Var : Integer := 5;
   type E_8 is (A, B, C);
   for E_8 use (1, Var, 9);                                         -- ERROR:

   type Int is range 1 .. 3;
   for Int use (1, 2, 3);                                           -- ERROR:

   type E_10 is (A, B, C);
   subtype S_10 is E_10;
   for S_10 use (1, 2, 3);                                          -- ERROR:

   V : E_1 := A;
   F : Float := 1.0;
begin
   Var := E_1'Enum_Rep (V);                                         -- OK.
   Var := E_1'Enum_Rep (1);                                         -- ERROR:
   V := E_1'Enum_Val (Var);                                         -- OK.
   V := E_1'Enum_Val (F);                                           -- ERROR:
   Var := Float'Enum_Rep (F);                                       -- ERROR:
end Errors;
