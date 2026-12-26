--  Many nested tasks, each waiting for those inside it
with Ada.Text_IO; use Ada.Text_IO;
procedure Divide_And_Conquer is
   type Numbers is array (Positive range <>) of Integer;
   procedure Add_Index (T : in out Numbers) is
      procedure Slice (First, Last : Integer) is
      begin
         if Last - First < 20 then
            for I in First .. Last loop
               T (I) := T (I) + I;
            end loop;
         else
            declare
               Middle : constant Integer := (First + Last) / 2;
               task Left_Part;
               task body Left_Part is
               begin
                  Slice (First, Middle);
               end Left_Part;
            begin
               Slice (Middle + 1, Last);
            end;
         end if;
      end Slice;
   begin
      Slice (T'First, T'Last);
   end Add_Index;

   A : Numbers (1 .. 1000) := (others => 0);
begin
   Add_Index (A);
   Put_Line (Boolean'Image (for all I in A'Range => A (I) = I));
end Divide_And_Conquer;
