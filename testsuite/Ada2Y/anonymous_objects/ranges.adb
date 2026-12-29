--  The prefix of F (X)'Range is evaluated once, and its objects are finalized.
--  GNAT 15 calls the function twice in memberships and in aggregates, does not
--  finalize the object of a loop before the first iteration, and crashes for
--  the lines with "for I in New_Roll" in an aggregate.
with Ada.Text_IO; use Ada.Text_IO;
with Tickets; use Tickets; use Tickets.Office;
procedure Ranges is
   type Numbers is array (Integer range <>) of Integer;
   type Table is array (Integer range <>, Integer range <>) of Integer;

   Calls : Natural := 0;

   function List return Numbers is
   begin
      Calls := Calls + 1;
      Put_Line ("  call" & Calls'Image);
      return (2 .. 4 => Calls);
   end List;

   function List_Of (N : Natural) return Numbers is
     (if N = 0 then List else (1 .. N => List (2)));

   function Square (N : Natural) return Table is
   begin
      Calls := Calls + 1;
      Put_Line ("  call" & Calls'Image);
      return (1 .. N => (3 .. N + 3 => 0));
   end Square;

   One   : constant Integer := Integer'Value ("1");
   Seven : constant Integer := Integer'Value ("7");

   A : Numbers := (1 .. 5 => 7);

   procedure Show_All (N : Numbers) is
   begin
      for E of N loop
         Put (E'Image);
      end loop;
      New_Line;
   end Show_All;
begin
   Title ("loops");
   for I in List'Range loop
      Show ("I", I);
   end loop;
   for I in reverse List_Of (0)'Range loop
      Show ("I", I);
   end loop;
   for I in Square (2)'Range (2) loop
      Show ("I", I);
   end loop;
   for I in New_Roll (2)'Range loop
      Show ("I", I);
   end loop;
   for I in Integer range List'Range loop
      Show ("I", I);
   end loop;
   Title ("memberships");
   if 3 in List'Range then
      Show ("yes", 3);
   end if;
   if One not in Seven | New_Roll (1)'Range | Square (2)'Range (2) then
      Show ("no", 1);
   else
      Show ("yes", 1);
   end if;
   Title ("slices");
   Show_All (A (List'Range));
   A (List'Range) := (1, 2, 3);
   Show_All (A);
   Title ("aggregates");
   A := (1 .. 5 => 1);
   A (List'Range) := (List'Range => 0);
   Show_All (A);
   Show_All ((List'Range => 5));
   Show_All ((for I in New_Roll (3)'Range => I * I));
   Show_All ((for I in New_Roll (3)'Range => 2));
   Show_All ((New_Roll (2)'Range => 2 + One));
   Title ("quantified expressions");
   if (for all I in List'Range => I in New_Roll (4)'Range) then
      Show ("all", 0);
   end if;
   if (for some X of A (List'Range) => X = 0) then
      Show ("some", 0);
   end if;
   Title ("end");
end Ranges;
