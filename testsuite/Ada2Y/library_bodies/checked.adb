with Ada.Text_IO;
--  The contract and the defaults are those of the declaration, too
procedure Checked (N : Positive; Times : Positive := 2)
  with Pre => N < 10, Post => Times < 5
is
begin
   for I in 1 .. Times loop
      Ada.Text_IO.Put_Line (N'Image);
   end loop;
end Checked;
