--  Count the words of a text.  Compare with examples/word_count.psl.

with Ada.Characters.Handling; use Ada.Characters.Handling;
with Ada.Containers.Indefinite_Ordered_Maps;
with Ada.Containers.Vectors;
with Ada.Strings.Unbounded; use Ada.Strings.Unbounded;
with Ada.Text_IO; use Ada.Text_IO;
procedure Word_Count is

   package Counters is new Ada.Containers.Indefinite_Ordered_Maps
     (Key_Type => String, Element_Type => Positive);

   type Entry_Type is record
      Word : Unbounded_String;
      Count : Positive;
   end record;

   function More_Frequent (Left, Right : Entry_Type) return Boolean is
     (Left.Count > Right.Count
        or else (Left.Count = Right.Count and then Left.Word < Right.Word));

   package Entry_Vectors is new Ada.Containers.Vectors (Positive, Entry_Type);
   package Sorting is new Entry_Vectors.Generic_Sorting (More_Frequent);

   Counts : Counters.Map;

   procedure Add (Word : String) is
      Position : constant Counters.Cursor := Counts.Find (To_Lower (Word));
   begin
      if Counters.Has_Element (Position) then
         Counts.Replace_Element (Position, Counters.Element (Position) + 1);
      else
         Counts.Insert (To_Lower (Word), 1);
      end if;
   end Add;

   procedure Add_Words (Line : String) is
      First : Positive := Line'First;
   begin
      for I in Line'First .. Line'Last + 1 loop
         if I > Line'Last or else not Is_Letter (Line (I)) then
            if I > First then
               Add (Line (First .. I - 1));
            end if;
            First := I + 1;
         end if;
      end loop;
   end Add_Words;

   Sorted : Entry_Vectors.Vector;
begin
   Add_Words ("How much wood would a woodchuck chuck,");
   Add_Words ("if a woodchuck could chuck wood?");
   Add_Words ("A woodchuck would chuck all the wood he could chuck,");
   Add_Words ("if a woodchuck could chuck wood.");

   Put_Line (Counts.Length'Image & " different words; in order:");
   for Position in Counts.Iterate loop
      Put (" " & Counters.Key (Position)
           & Counters.Element (Position)'Image);
      Sorted.Append
        (Entry_Type'(To_Unbounded_String (Counters.Key (Position)),
                     Counters.Element (Position)));
   end loop;
   New_Line;

   Sorting.Sort (Sorted);
   Put_Line ("Most frequent:");
   for E of Sorted loop
      exit when E.Count < 4;
      Put_Line ("  " & To_String (E.Word) & E.Count'Image);
   end loop;
end Word_Count;
