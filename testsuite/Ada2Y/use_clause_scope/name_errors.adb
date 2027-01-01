--  Names that no use clause makes visible
with Ada.Text_IO; use Ada.Text_IO;
with Lp, Lq;
procedure Name_Errors is
   V : Integer := X;            --  Before the clause
   package K is
      use Lp;
      Z : Integer := X;
   end K;
   use K;
   W : Integer := X;            --  Not through K
begin
   declare
      use Lp;
   begin
      V := X;
      declare
         use Lq;
      begin
         V := X;                --  In both packages
      end;
   end;
   V := X;                      --  After the block
end Name_Errors;
