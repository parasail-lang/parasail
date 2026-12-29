--  An anonymous object is finalized at the end of the innermost range,
--  initial value or association, and not only with the enclosing statement.
--  GNAT 15 finalizes the objects of "Integer range L .. H" in a loop, and of
--  lists of choices, only at the end of the statement.
with Tickets; use Tickets; use Tickets.Office;
procedure Scopes is
   type Numbers is array (Integer range <>) of Integer;
   type Table is array (1 .. 2, 1 .. 2) of Integer;
   type Small is range 1 .. 4;
   subtype Even is Small with Static_Predicate => Even in 2 | 4;
   type Small_Numbers is array (Small) of Integer;
   type Color is (Red, Green, Blue);
   type Color_Numbers is array (Color) of Integer;

   function Seen (Number : Integer) return Integer is
   begin
      Show ("seen", Number);
      return Number;
   end Seen;

   function Extended return Integer is
   begin
      return R : Integer := New_Ticket (1).Number do
         Show ("R", R);
         R := R + 1;
      end return;
   end Extended;

   function Extended_Ticket return Ticket is
   begin
      return R : Ticket := New_Wallet (2).First do
         Show ("R", R.Number);
         R.Number := R.Number + 1;
      end return;
   end Extended_Ticket;

   function Extended_Label return Label is
   begin
      return R : Label (New_Ticket (3).Number) do
         Show ("R", R.Length);
      end return;
   end Extended_Label;

   function Fails return Ticket is
   begin
      return R : Ticket := New_Wallet (4).First do
         Show ("R", R.Number);
         raise Program_Error;
      end return;
   end Fails;

   procedure List (N : Numbers) is
   begin
      for E of N loop
         Show ("list", E);
      end loop;
   end List;

   T : Table;
   P : Small_Numbers;
   C : Color_Numbers;
begin
   Title ("range of a loop");
   for I in 1 .. New_Ticket (2).Number loop
      Show ("I", I);
   end loop;
   for I in reverse New_Ticket (1).Number .. 2 loop
      Show ("I", I);
      for J in I .. New_Ticket (I).Number loop
         Show ("J", J);
      end loop;
   end loop;
   Show ("null range", 0);
   for I in 2 .. New_Ticket (1).Number loop
      Show ("I", I);
   end loop;
   for I in Integer range New_Wallet (1).Count .. New_Outer (2).Inner.Count
     when I /= 2
   loop
      Show ("I", I);
   end loop;
   Title ("declare expression in a range");
   for I in 1 .. (declare
                    T : constant Ticket := New_Ticket (2);
                  begin T.Number)
   loop
      Show ("I", I);
   end loop;
   Title ("quantified expression");
   if (for all I in 1 .. New_Ticket (2).Number => Seen (I) > 0) then
      Show ("all", 0);
   end if;
   Title ("extended return");
   Show ("result", Extended);
   Show ("result", Extended_Ticket.Number);
   Show ("result", Extended_Label.Length);
   begin
      Show ("result", Fails.Number);
   exception
      when Program_Error => Show ("failed", 0);
   end;
   Title ("choices");
   List ((1 | 3 => Seen (New_Ticket (1).Number), 2 => 5));
   List ((1 .. 2 | 3 => Seen (New_Ticket (2).Number)));
   T := (1 | 2 => (1 | 2 => Seen (New_Ticket (3).Number)));
   Show ("T", T (2, 2));
   P := (Even | 1 => Seen (New_Ticket (4).Number), 3 => 0);
   Show ("P", P (4));
   C := (Red | Blue => Seen (New_Ticket (5).Number), others => 0);
   Show ("C", C (Blue));
   Title ("choices, controlled components");
   declare
      R : Roll := (1 | 2 => New_Ticket (6), 3 => New_Ticket (7));
   begin
      Show ("R", R (2).Number);
   end;
   Title ("choices, iterated");
   List ((for I in 1 | 3 => Seen (New_Ticket (I).Number),
          for I in 2 .. 2 => Seen (New_Ticket (I).Number)));
   Title ("end");
end Scopes;
