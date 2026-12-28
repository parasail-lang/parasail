--  Images of language-defined types

with Ada.Text_IO; use Ada.Text_IO;
with Ada.Containers.Doubly_Linked_Lists;
with Ada.Containers.Hashed_Maps;
with Ada.Containers.Indefinite_Ordered_Maps;
with Ada.Containers.Indefinite_Vectors;
with Ada.Containers.Multiway_Trees;
with Ada.Containers.Ordered_Sets;
with Ada.Numerics.Big_Numbers.Big_Integers;
with Ada.Numerics.Big_Numbers.Big_Reals;
with Ada.Numerics.Discrete_Random;
with Ada.Numerics.Float_Random;
with Ada.Strings.Bounded;
with Ada.Strings.Text_Buffers.Unbounded;
with Ada.Strings.Unbounded; use Ada.Strings.Unbounded;
with Ada.Strings.Wide_Unbounded; use Ada.Strings.Wide_Unbounded;
with Ada.Task_Identification; use Ada.Task_Identification;
procedure Library_Types is
   type Color is (Red, Amber, Green);

   function Hash (C : Color) return Ada.Containers.Hash_Type is
     (Ada.Containers.Hash_Type'Mod (Color'Pos (C) - 1));

   package Words is new Ada.Containers.Indefinite_Vectors (Positive, String);
   package Colors is new Ada.Containers.Doubly_Linked_Lists (Color);
   package Counts is new Ada.Containers.Hashed_Maps
     (Color, Integer, Hash, "=");
   package Lists is new Ada.Containers.Indefinite_Ordered_Maps
     (String, Colors.List, "=" => Colors."=");
   package Sets is new Ada.Containers.Ordered_Sets (Integer);
   package Trees is new Ada.Containers.Multiway_Trees (Integer);
   package Names is new Ada.Strings.Bounded.Generic_Bounded_Length (10);
   package Random_Colors is new Ada.Numerics.Discrete_Random (Color);

   use type Trees.Cursor;

   type Rec is record
      Name  : Unbounded_String := To_Unbounded_String ("say ""hi""");
      Codes : Sets.Set := [3, 1];
   end record;

   package Big renames Ada.Numerics.Big_Numbers.Big_Integers;
   package Big_R renames Ada.Numerics.Big_Numbers.Big_Reals;

   W : Words.Vector := ["one", "two"];
   L : constant Colors.List := [Green, Red];
   C : constant Counts.Map := [Amber => 5];
   M : constant Lists.Map := ["x" => [Red], "a" => []];
   T : Trees.Tree;
   R : Rec;
   B : constant Names.Bounded_String := Names.To_Bounded_String ("abc");
   F : Ada.Numerics.Float_Random.Generator;
   G : Random_Colors.Generator;
   FS : Ada.Numerics.Float_Random.State;
   GS : Random_Colors.State;
   Buffer : Ada.Strings.Text_Buffers.Unbounded.Buffer_Type;
begin
   Put_Line (W'Image);
   Put_Line (L'Image & Colors.Empty_List'Image);
   Put_Line (C'Image);
   Put_Line (M'Image);
   T.Append_Child (T.Root, 1);
   T.Append_Child (T.Root, 2);
   T.Append_Child (Trees.First_Child (T.Root), 11);
   T.Append_Child (Trees.First_Child (T.Root), 12);
   Put_Line (T'Image);
   Put_Line (R'Image);
   Put_Line (B'Image & To_Unbounded_Wide_String ("wide")'Image);
   Put_Line (Big.To_Big_Integer (12)'Image
             & Big_R."/" (Big.To_Big_Integer (1),
                          Big.To_Big_Integer (4))'Image);

   Ada.Numerics.Float_Random.Save (F, FS);
   Random_Colors.Save (G, GS);
   Put_Line (Boolean'Image (FS'Image = Ada.Numerics.Float_Random.Image (FS))
             & Boolean'Image (GS'Image = Random_Colors.Image (GS))
             & Boolean'Image
                 (Current_Task'Image = Image (Current_Task)));

   W.Delete_First;
   Words.Vector'Put_Image (Buffer, W);
   Big.Big_Integer'Put_Image (Buffer, 7);
   Put_Line (Buffer.Get);
end Library_Types;
