--  Counting words with ordered and hashed maps, and unbounded strings

with Ada.Text_IO;           use Ada.Text_IO;
with Ada.Strings.Unbounded; use Ada.Strings.Unbounded;
with Ada.Strings.Fixed;
with Ada.Strings.Hash;
with Ada.Characters.Handling;
with Ada.Containers.Indefinite_Ordered_Maps;
with Ada.Containers.Indefinite_Hashed_Maps;
with Ada.Containers.Ordered_Sets;

procedure Words is
   package Counters is new Ada.Containers.Indefinite_Ordered_Maps
     (Key_Type => String, Element_Type => Natural);
   package Lengths is new Ada.Containers.Indefinite_Hashed_Maps
     (Key_Type => String, Element_Type => Natural,
      Hash => Ada.Strings.Hash, Equivalent_Keys => "=");
   package Character_Sets is new Ada.Containers.Ordered_Sets (Character);

   Text : constant String :=
     "the cat and the dog saw The other cat and ran";
   Count   : Counters.Map;
   Length  : Lengths.Map;
   Letters : Character_Sets.Set;

   procedure Add (Word : String) is
      Key : constant String := Ada.Characters.Handling.To_Lower (Word);
   begin
      if Count.Contains (Key) then
         Count (Key) := Count (Key) + 1;
      else
         Count.Insert (Key, 1);
      end if;
      Length.Include (Key, Word'Length);
      for C of Key loop
         Letters.Include (C);
      end loop;
   end Add;

   First, Last : Natural;
   Line : Unbounded_String;

begin
   First := Text'First;
   while First <= Text'Last loop
      Last := Ada.Strings.Fixed.Index (Text (First .. Text'Last), " ");
      if Last = 0 then
         Last := Text'Last + 1;
      end if;
      Add (Text (First .. Last - 1));
      First := Last + 1;
   end loop;

   for C in Count.Iterate loop
      Put_Line (Counters.Key (C) & Natural'Image (Counters.Element (C)));
   end loop;
   Put_Line (Natural'Image (Length.Element ("other"))
             & Natural'Image (Natural (Length.Length)));
   for C of Letters loop
      Append (Line, C);
   end loop;
   Put_Line (To_String (Line)
             & Natural'Image (Ada.Strings.Unbounded.Length (Line)));
   Put_Line (Ada.Strings.Fixed.Head (Slice (Line, 2, 4), 6, '.')
             & Ada.Strings.Fixed.Trim ("  x ", Ada.Strings.Both)
               & Ada.Strings.Fixed."*" (3, "ab"));
end Words;
