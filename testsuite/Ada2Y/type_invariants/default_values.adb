with Ada.Text_IO; use Ada.Text_IO;
procedure Default_Values is
   --  Invariants are checked after initialization by default
   package P is
      type Odd is private;
      type Hidden (<>) is private;
      type Given is private;
      function Make return Hidden;
   private
      type Odd is record N : Integer := 0; end record
        with Type_Invariant => Odd.N mod 2 = 1;
      type Hidden is record N : Integer := 0; end record
        with Type_Invariant => Hidden.N mod 2 = 1;
      type Given is record N : Integer := 1; end record
        with Type_Invariant => Given.N mod 2 = 1;
      function Make return Hidden is ((N => 3));
   end P;
   package body P is
      H : Hidden;   --  No check, 7.3.2 (10/4)
   end P;
   type Rec is record A : Integer := 1; B : P.Odd; end record;
   type Arr is array (1 .. 2) of P.Odd;
   type Good is array (1 .. 2) of P.Given;
   type Ptr is access P.Odd;
   type GPtr is access P.Given;
   procedure Report (S : String) is begin Put_Line (S); end Report;
begin
   begin declare Z : Rec; begin Report ("wrong record"); end;
   exception when others => Report ("right record"); end;
   begin declare Z : Arr; begin Report ("wrong array"); end;
   exception when others => Report ("right array"); end;
   begin declare Z : Good; begin Report ("right good array"); end;
   exception when others => Report ("wrong good array"); end;
   begin declare Z : Ptr := new P.Odd; begin Report ("wrong allocator"); end;
   exception when others => Report ("right allocator"); end;
   begin declare Z : GPtr := new P.Given; begin Report ("right good allocator"); end;
   exception when others => Report ("wrong good allocator"); end;
   begin declare Z : Rec := (A => 1, B => <>); begin Report ("wrong box"); end;
   exception when others => Report ("right box"); end;
   begin declare package Q is Z : P.Odd; end Q; begin Report ("wrong package"); end;
   exception when others => Report ("right package"); end;
end Default_Values;
