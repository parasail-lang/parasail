--  A Finalize that fails during the propagation of an exception (RM 7.6.1 (19))
with Ada.Text_IO; use Ada.Text_IO; with Ada.Finalization; with Ada.Exceptions; use Ada.Exceptions;
procedure Failing_Finalize is
   My : exception;
   type T (Bad : Boolean := False) is new Ada.Finalization.Limited_Controlled with record N : Integer := 0; end record;
   overriding procedure Finalize (X : in out T) is
   begin Put_Line ("fin" & X.N'Image); if X.Bad then raise Constraint_Error; end if; end;
   procedure A (K : Integer) is
      X : T (True); Y : T;
      Zero : Integer := 0;
   begin
      X.N := 1; Y.N := 2;
      if K = 1 then raise My; else K_Loop : for I in 1 .. 3 loop Zero := Zero / (Zero + I - 2); end loop K_Loop; end if;
   end A;
   procedure B (K : Integer) is Z : T; begin Z.N := 5; A (K); end B;
   procedure C (K : Integer) is
      Z : T (True);
   begin
      Z.N := 6;
      begin A (K); exception when Program_Error => Put_Line ("C: PE"); end;
      raise My;
   end C;
   type R is limited record A : T (True); B : Integer := 1; end record;
   function Fail return Integer is begin raise My; return 1; end;
   function Mk return R is begin return (A => (Ada.Finalization.Limited_Controlled with Bad => True, N => 8), B => Fail); end;
begin
   for K in 1 .. 2 loop
      begin B (K); exception when E : others => Put_Line (Exception_Name (E)); end;
      begin C (K); exception when E : others => Put_Line (Exception_Name (E)); end;
   end loop;
   begin
      declare V : R := Mk; begin Put_Line ("no"); end;
   exception when E : others => Put_Line (Exception_Name (E)); end;
   --  an abort
   declare
      task W;
      task body W is X : T (True); begin X.N := 11; delay 100.0; end W;
   begin
      delay 0.1; abort W;
   end;
   begin
      select delay 0.1; Put_Line ("timeout");
      then abort declare X : T (True); begin X.N := 12; loop delay 0.01; end loop; end;
      end select;
   exception when E : others => Put_Line (Exception_Name (E)); end;
   Put_Line ("end");
end Failing_Finalize;
