--  Use clauses in the context clauses of subunits
with Ada.Text_IO; use Ada.Text_IO;
procedure Subunits is
   procedure R is separate;
   package S is
      procedure Go;
   end S;
   package body S is separate;
   protected Prot is
      procedure Show;
      function Get return Integer;
   end Prot;
   protected body Prot is separate;
begin
   R;
   S.Go;
   Prot.Show;
   Put_Line (Prot.Get'Image);
end Subunits;
