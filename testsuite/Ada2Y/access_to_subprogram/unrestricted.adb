--  The attribute Unrestricted_Access of GNAT has no accessibility check, and
--  can be used for a protected subprogram, too
with Ada.Text_IO; use Ada.Text_IO;
procedure Unrestricted is
   type Proc is access procedure;
   type Prot is access protected procedure;
   P : Proc;
   Q : Prot;
   procedure Nested is
      Count : Integer := 0;
      procedure Inner is
      begin
         Count := Count + 1;
         Put_Line ("inner" & Count'Image);
      end Inner;
      protected Obj is
         procedure Op;
      end Obj;
      protected body Obj is
         procedure Op is
         begin
            Put_Line ("op");
         end Op;
      end Obj;
   begin
      P := Inner'Unrestricted_Access;
      P.all;
      P.all;
      Q := Obj.Op'Unrestricted_Access;
      Q.all;
   end Nested;
begin
   Nested;
end Unrestricted;
