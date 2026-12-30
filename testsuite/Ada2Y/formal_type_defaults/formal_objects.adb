--  Formal types with a default, with formal objects and subprograms that
--  depend on them, and where the names in the default are looked up
with Ada.Text_IO; use Ada.Text_IO;
procedure Formal_Objects is

   package Base is
      subtype Percent is Integer range 0 .. 100;
      generic
         type Number is range <> or use Percent;
         type Element is private or use Number;
         type Index is (<>) or use Boolean;
         type List is array (Index) of Element;
         Start : Element;
         with function Image (E : Element) return String is <>;
      package Tables is
         type Table is record
            Items : List := (others => Start);
         end record;
         procedure Put (T : Table);
         Last : constant Number := Number'Last;
      end Tables;
   end Base;

   package body Base is
      package body Tables is
         procedure Put (T : Table) is
         begin
            for I in Index loop
               Put (Index'Image (I) & "=" & Image (T.Items (I)) & " ");
            end loop;
            New_Line;
         end Put;
      end Tables;
   end Base;

   subtype Percent is Integer range 0 .. 9;  --  not the default

   function Image (E : Integer) return String is (Integer'Image (E));
   function Image (E : Character) return String is ((1 => E));

   type Pair is array (Boolean) of Base.Percent;
   type Letters is array (Boolean) of Character;
   package Numbers is new Base.Tables (List => Pair, Start => 5);
   package Chars is new Base.Tables
     (Element => Character, List => Letters, Start => 'x');

   T : Numbers.Table;
   C : Chars.Table;
   N : Integer := 101;
begin
   T.Items (True) := 7;
   Numbers.Put (T);
   Chars.Put (C);
   Put_Line (Integer'Image (Integer (Numbers.Last)));

   --  The constraint of the default is checked
   declare
      generic
         type Number is range <> or use Base.Percent;
      function Convert (I : Integer) return Number;
      function Convert (I : Integer) return Number is (Number (I));
      function To_Percent is new Convert;
      function To_Integer is new Convert (Integer);
   begin
      Put_Line (Integer'Image (To_Integer (N)));
      Put_Line (Integer'Image (To_Percent (N)));
   exception
      when Constraint_Error =>
         Put_Line ("Constraint_Error");
   end;
end Formal_Objects;
