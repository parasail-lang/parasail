--  Variables of unconstrained array subtypes without an initial value
with Ada.Text_IO; use Ada.Text_IO;
procedure Arrays is

   procedure Show (Name, S : String) is
   begin
      Put_Line (Name & S'First'Image & S'Last'Image & " """ & S & """");
   end Show;

   package Names is
      Last_Name : String;
      procedure Add (C : Character);
   end Names;

   package body Names is
      procedure Add (C : Character) is
      begin
         Last_Name := @ & C;
      end Add;
   end Names;

   type Level is range -3 .. 3;
   type Counts is array (Level range <>) of Natural;
   type Grid is array (Positive range <>, Character range <>) of Boolean;
   type Text is new String;

   generic
      type Element is private;
      type List is array (Positive range <>) of Element;
   package Lists is
      Items : List;
      procedure Add (E : Element);
   end Lists;

   package body Lists is
      procedure Add (E : Element) is
      begin
         Items := Items & E;
      end Add;
   end Lists;

   package Int_Lists is new Lists (Character, String);

   function Repeated (S : String; N : Natural) return String is
   begin
      return R : String do
         for I in 1 .. N loop
            R := R & S;
         end loop;
      end return;
   end Repeated;

   task Worker is
      entry Put (S : String);
      entry Get (S : out String; Last : out Natural);
   end Worker;

   task body Worker is
      Line : String;
   begin
      loop
         select
            accept Put (S : String) do
               Line := Line & S;
            end Put;
         or
            accept Get (S : out String; Last : out Natural) do
               S (S'First .. S'First + Line'Length - 1) := Line;
               Last := S'First + Line'Length - 1;
            end Get;
            Line := "";
         or
            terminate;
         end select;
      end loop;
   end Worker;

   S, T    : String;
   C       : Counts;
   G       : Grid;
   X       : Text;
   Numbers : array (Positive range <>) of Integer;
   Buffer  : String (1 .. 10);
   Last    : Natural;
begin
   Show ("S:", S);
   S := "hello";
   Show ("S:", S);
   T := S (2 .. 4);
   Show ("T:", T);
   S := (if T'Length = 3 then T (4 .. 4) else "no");
   Show ("S:", S);
   S := (7 => 'a', 8 => 'b');
   Show ("S:", S);
   S := ('c', 'd', 'e');
   Show ("S:", S);
   S := S & S;
   Show ("S:", S);
   S (2 .. 3) := "xy";
   Show ("S:", S);
   for Char of S loop
      Char := '-';
   end loop;
   Show ("S:", S);
   S := [];
   Show ("S:", S);
   begin
      S := "abc";
      S (1 .. 2) := "x";
   exception
      when Constraint_Error => Show ("A slice is constrained:", S);
   end;

   Put_Line ("Counts:" & C'First'Image & C'Last'Image & C'Length'Image);
   C := (4, 5);
   Put_Line ("Counts:" & C'First'Image & C'Last'Image & C (-2)'Image);

   Put_Line ("Grid:" & G'Length (1)'Image & G'Length (2)'Image & " "
             & Character'Pos (G'First (2))'Image);
   G := (1 .. 2 => ('a' .. 'c' => True));
   Put_Line ("Grid:" & G'Length (1)'Image & G'Length (2)'Image & " "
             & G'First (2) & G'Last (2));

   X := "derived";
   X := X & '!';
   Show ("Text:", String (X));
   String (X) := "view conversion";
   Show ("Text:", String (X));

   Numbers := (3, 2, 1);
   Put_Line ("Numbers:" & Numbers'Length'Image);

   Names.Add ('a');
   Names.Add ('b');
   Show ("Names:", Names.Last_Name);

   Int_Lists.Add ('p');
   Int_Lists.Add ('q');
   Show ("Lists:", Int_Lists.Items);

   Show ("Repeated:", Repeated ("ab", 3));

   Worker.Put ("one");
   Worker.Put (" two");
   Worker.Get (Buffer, Last);
   Show ("Worker:", Buffer (1 .. Last));

   declare
      type By_Boolean is array (Boolean range <>) of Integer;
   begin
      declare
         None : By_Boolean;   --  False has no predecessor
      begin
         Put_Line ("Wrong" & None'Length'Image);
      end;
   exception
      when Constraint_Error => Put_Line ("No empty array");
   end;
end Arrays;
