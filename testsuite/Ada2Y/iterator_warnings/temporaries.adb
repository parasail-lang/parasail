--  A loop over the iterator of a container that is finalized before the loop
--  starts: a warning, and Program_Error (RM 7.6.1, A.18.2)
with Ada.Containers.Indefinite_Ordered_Maps;
with Ada.Containers.Multiway_Trees;
with Ada.Containers.Vectors;
with Ada.Text_IO; use Ada.Text_IO;

procedure Temporaries is

   package Integers is new Ada.Containers.Vectors (Positive, Integer);
   package Maps is new Ada.Containers.Indefinite_Ordered_Maps
     (String, Integer);
   package Trees is new Ada.Containers.Multiway_Trees (Integer);
   use Integers;

   type Pair is record
      Items : Vector;
   end record;

   function Filled (N : Natural) return Vector is
   begin
      return Result : Vector do
         for I in 1 .. N loop
            Result.Append (I);
         end loop;
      end return;
   end Filled;

   function Two return Vector is (Filled (2));
   function Paired return Pair is (Items => Filled (2));
   function Names return Maps.Map is (["a" => 1]);
   function A_Tree return Trees.Tree is (Trees.Empty_Tree);

   procedure Try (Number : Positive) is
   begin
      case Number is
         when 1 =>
            for C in Filled (2).Iterate loop
               Put_Line ("not here");
            end loop;
         when 2 =>
            for C in Two.Iterate loop
               Put_Line ("not here");
            end loop;
         when 3 =>
            for C in Iterate (Filled (2)) loop
               Put_Line ("not here");
            end loop;
         when 4 =>
            for C in reverse Iterate (Container => Two) loop
               Put_Line ("not here");
            end loop;
         when 5 =>
            for C in Paired.Items.Iterate loop
               Put_Line ("not here");
            end loop;
         when 6 =>
            for C in Vector'([1, 2]).Iterate loop
               Put_Line ("not here");
            end loop;
         when 7 =>
            for C in Vector'(Two).Iterate loop
               Put_Line ("not here");
            end loop;
         when 8 =>
            for C in Names.Iterate loop
               Put_Line ("not here");
            end loop;
         when 9 =>
            for C in A_Tree.Iterate loop
               Put_Line ("not here");
            end loop;
         when others =>
            parallel for C in Two.Iterate loop
               null;
            end loop;
      end case;
      Put_Line (Number'Image & " allowed");
   exception
      when Program_Error =>
         Put_Line (Number'Image & " Program_Error");
   end Try;

begin
   for I in 1 .. 10 loop
      Try (I);
   end loop;
end Temporaries;
