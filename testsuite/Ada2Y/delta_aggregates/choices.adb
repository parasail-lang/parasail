with Ada.Text_IO; use Ada.Text_IO;
--  An iterated component with several choices (GNAT 15 rejects it)
procedure Choices is
   type Day is (Mon, Tue, Wed, Thu, Fri, Sat, Sun);
   subtype Weekend is Day range Sat .. Sun;
   type Hours is array (Day) of Natural;
   H : Hours := (others => 8);
begin
   H := (H with delta for D in Mon | Wed .. Thu | Weekend => Day'Pos (D));
   for N of H loop Put (N'Image); end loop;
   New_Line;
end Choices;
