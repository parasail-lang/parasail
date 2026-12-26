--  Generic subprograms and packages with formal types, objects,
--  subprograms and packages
with Ada.Text_IO; use Ada.Text_IO;
procedure Generic_Units is
   generic
      type Item is private;
   procedure Swap (X, Y : in out Item);
   procedure Swap (X, Y : in out Item) is
      T : constant Item := X;
   begin
      X := Y;
      Y := T;
   end Swap;

   generic
      type Item is private;
      type Index is (<>);
      type Vector is array (Index range <>) of Item;
      with function "<" (L, R : Item) return Boolean is <>;
   procedure Sort (V : in out Vector);
   procedure Sort (V : in out Vector) is
      procedure Exchange is new Swap (Item);
   begin
      for I in V'First .. Index'Pred (V'Last) loop
         for J in Index'Succ (I) .. V'Last loop
            if V (J) < V (I) then
               Exchange (V (I), V (J));
            end if;
         end loop;
      end loop;
   end Sort;

   generic
      Capacity : Positive;
      type Element (<>) is private;
      with function Image (E : Element) return String;
   package Stacks is
      procedure Push (E : Element);
      procedure Show;
      Full : exception;
   private
      type Element_Access is access Element;
      Data : array (1 .. Capacity) of Element_Access;
      Top : Natural := 0;
   end Stacks;
   package body Stacks is
      procedure Push (E : Element) is
      begin
         if Top = Capacity then
            raise Full;
         end if;
         Top := Top + 1;
         Data (Top) := new Element'(E);
      end Push;
      procedure Show is
      begin
         for I in reverse 1 .. Top loop
            Put (Image (Data (I).all) & " ");
         end loop;
         New_Line;
      end Show;
   end Stacks;

   generic
      type Number is range <>;
   package Arithmetic is
      function Power (Base : Number; Exponent : Natural) return Number'Base;
      Largest : constant Number := Number'Last;
   end Arithmetic;
   package body Arithmetic is
      function Power (Base : Number; Exponent : Natural) return Number'Base is
         Result : Number'Base := 1;
      begin
         for I in 1 .. Exponent loop
            Result := Result * Base;
         end loop;
         return Result;
      end Power;
   end Arithmetic;

   generic
      with package Numbers is new Arithmetic (<>);
      use Numbers;
   function Sum_Of_Squares (Last : Numbers.Number) return Numbers.Number'Base;
   function Sum_Of_Squares (Last : Numbers.Number) return Numbers.Number'Base
   is
      Sum : Numbers.Number'Base := 0;
   begin
      for I in 1 .. Last loop
         Sum := Sum + Power (I, 2);
      end loop;
      return Sum;
   end Sum_Of_Squares;

   type Day is (Mon, Tue, Wed);
   type Integers is array (Positive range <>) of Integer;
   type By_Day is array (Day range <>) of Character;
   procedure Sort_Up is new Sort (Integer, Positive, Integers);
   procedure Sort_Down is new Sort (Integer, Positive, Integers, ">");
   procedure Sort_Days is new Sort (Character, Day, By_Day);
   function Same (S : String) return String is (S);
   package Words is new Stacks (2, String, Same);
   package Days is new Stacks (5, Day, Day'Image);
   type Small is range 1 .. 10;
   package Small_Numbers is new Arithmetic (Small);
   function Squares is new Sum_Of_Squares (Small_Numbers);

   V : Integers := (3, 1, 4, 1, 5, 9, 2, 6);
   W : By_Day := ('z', 'x', 'y');
begin
   Sort_Up (V);
   for X of V loop Put (X'Image); end loop;
   New_Line;
   Sort_Down (V);
   for X of V loop Put (X'Image); end loop;
   New_Line;
   Sort_Days (W);
   Put_Line (W (Mon) & W (Tue) & W (Wed));
   Days.Push (Tue);
   Days.Push (Mon);
   Days.Show;
   begin
      Words.Push ("first");
      Words.Push ("2nd");
      Words.Push ("third");
   exception
      when Days.Full => Put_Line ("wrong exception");
      when Words.Full => Words.Show;
   end;
   Put_Line (Small_Numbers.Largest'Image & Small_Numbers.Power (2, 6)'Image
             & Squares (4)'Image);
end Generic_Units;
