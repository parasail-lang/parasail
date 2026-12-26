--  Access to subprograms

with Ada.Text_IO; use Ada.Text_IO;
procedure Subprogram_Values is
   type P_Acc is access procedure (X : in out Integer; S : String);
   type Rec is record A : P_Acc; end record;
   R : Rec;
   procedure Run (P : P_Acc; X : in out Integer) is
   begin
      P (X, "hi");
   end Run;
   V : Integer := 1;
begin
   declare
      Loc : Integer := 10;
      procedure Inner (X : in out Integer; S : String) is
      begin
         Put_Line (S & Integer'Image (X)); X := X + Loc; Loc := Loc + 1;
      end Inner;
   begin
      R.A := Inner'Unrestricted_Access;
      Run (R.A, V); Run (R.A, V);
      R.A.all (V, "all");
      R.A (V, "x");
      Put_Line (Integer'Image (V) & Integer'Image (Loc));
   end;
end Subprogram_Values;
