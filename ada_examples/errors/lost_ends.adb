--  An "end loop" and a "begin" are missing.  Counting "end"s would put the
--  blame at the end of the file; the indentation shows where they belong.
with Ada.Text_IO; use Ada.Text_IO;
procedure Lost_Ends is
   type Table is array (1 .. 3, 1 .. 3) of Integer;

   procedure Show (T : Table) is
   begin
      for I in T'Range (1) loop
         for J in T'Range (2) loop
            Put (T (I, J)'Image);
         New_Line;
      end loop;
   end Show;

   function Trace (T : Table) return Integer is
      Sum : Integer := 0;
      for I in T'Range (1) loop
         Sum := Sum + T (I, I);
      end loop;
      return Sum;
   end Trace;

   Unit : constant Table := (others => (others => 1));
begin
   Show (Unit);
   Put_Line (Trace (Unit)'Image);
end Lost_Ends;
