--  Endless recursion raises Storage_Error, and the program goes on
with Ada.Text_IO; use Ada.Text_IO;
procedure Stack_Overflow is
   N : Integer := 1000;
   M : Integer := 0;
   procedure Overflow is
   begin
      N := N + M;
      declare
         A : array (1 .. N) of Integer;
      begin
         A (N) := M;
         if N > M then
            Overflow;
         end if;
         M := A (N);
      end;
   end Overflow;
begin
   begin
      Overflow;
      Put_Line ("no exception");
   exception
      when Storage_Error => Put_Line ("Storage_Error");
   end;
end Stack_Overflow;
