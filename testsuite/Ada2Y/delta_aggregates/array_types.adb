with Ada.Text_IO; use Ada.Text_IO;
--  Delta aggregates for arrays
procedure Array_Types is
   type Day is (Mon, Tue, Wed, Thu, Fri, Sat, Sun);
   subtype Weekend is Day range Sat .. Sun;
   type Hours is array (Day) of Natural;
   type List is array (Positive range <>) of Integer;
   type Row is array (1 .. 3) of Integer;
   type Grid is array (1 .. 2) of Row;
   type Byte is mod 256;
   type Table is array (Byte range <>) of Boolean;

   procedure Show (H : Hours) is
   begin
      for N of H loop Put (N'Image); end loop;
      New_Line;
   end Show;
   procedure Show (L : List) is
   begin
      Put (L'First'Image & " ..");
      for N of L loop Put (N'Image); end loop;
      New_Line;
   end Show;

   Usual : constant Hours := (Weekend => 0, others => 8);
   L     : List (3 .. 7) := (3, 4, 5, 6, 7);
   G     : Grid := (others => (1, 2, 3));
   T     : Table (250 .. 255) := (others => False);
   Num   : Natural := 0;

   function Next return Integer is
   begin
      Num := Num + 1;
      return Num;
   end Next;

begin
   Show ((Usual with delta Tue => 4));
   Show ([Usual with delta Weekend => 1, Mon | Wed .. Thu => 7]);
   Show (Hours'(Usual with delta for D in Mon .. Wed => Day'Pos (D)));
   Show ((L with delta 4 => 0));
   Show ((L (4 .. 6) with delta 6 => L (3), 4 => L (7)));
   Show ((L with delta 3 .. 7 => 1, 5 => 2));       --  The last one counts
   Show ((L with delta 3 .. 5 => Next, 7 => Next)); --  Evaluated for each
   Show ((L with delta for I in 4 .. 6 => L (I) * L (I - 1)));
   Show ((L with delta 9 .. 8 => 0));
   L := (L with delta 3 => L (4), 4 => L (3));
   Show (L);
   G := (G with delta 2 => (G (2) with delta 1 .. 2 => 9));
   Put_Line (G (1) (1)'Image & G (2) (1)'Image & G (2) (2)'Image
             & G (2) (3)'Image);
   T := (T with delta 252 .. 255 => True);
   for B of T loop Put (if B then '1' else '0'); end loop;
   New_Line;
   Put_Line (String'("secret" with delta 2 .. 5 => '*'));
   begin
      L := (L with delta 7 .. 8 => 1);
      Put_Line ("no exception");
   exception
      when Constraint_Error => Put_Line ("index out of range");
   end;
   Show (L);
end Array_Types;
