--  Stable containers as views of ordinary ones, and as containers of their own
with Ada.Containers.Bounded_Ordered_Maps;
with Ada.Containers.Indefinite_Vectors;
with Ada.Containers.Ordered_Sets;
with Ada.Containers.Vectors;
with Ada.Text_IO; use Ada.Text_IO;
procedure Views_And_Copies is

   package Integer_Vectors is new Ada.Containers.Vectors (Positive, Integer);
   package String_Vectors is
     new Ada.Containers.Indefinite_Vectors (Positive, String);
   package Integer_Sets is new Ada.Containers.Ordered_Sets (Integer);
   package Prices is
     new Ada.Containers.Bounded_Ordered_Maps (Character, Integer);
   use Integer_Vectors, String_Vectors;

   Numbers : aliased Integer_Vectors.Vector := [30, 10, 20];

   procedure Append (Text : String) is
   begin
      Numbers.Append (Numbers.Last_Element + 1);
      Put_Line (Text & ": appended, length" & Numbers.Length'Image);
   exception
      when Program_Error =>
         Put_Line (Text & ": Program_Error");
   end Append;

   procedure Show (List : Integer_Vectors.Stable.Vector) is
   begin
      for Number of List loop
         Put (Number'Image);
      end loop;
      New_Line;
   end Show;

begin
   Append ("No view");
   declare
      View : Integer_Vectors.Stable.Vector (Numbers'Access);
      package Sorting is new Integer_Vectors.Stable.Generic_Sorting;
   begin
      Append ("With a view");
      Put_Line (Numbers.Tampering_With_Elements_Prohibited'Image
                & Numbers.Tampering_With_Cursors_Prohibited'Image);
      View (2) := 11;
      Sorting.Sort (View);
      Show (View);
      Put_Line (Numbers'Image);
   end;
   Append ("View finalized");

   declare
      Saved : Integer_Vectors.Stable.Vector :=
        Integer_Vectors.Stable.Copy (Numbers);
   begin
      Numbers.Clear;
      Numbers.Append (0);
      Saved.Replace_Element (1, 99);
      Show (Saved);
      Integer_Vectors.Stable.Assign (Numbers, Saved);
      Append ("With a copy");
   end;

   declare
      Words : aliased String_Vectors.Vector := ["one", "two", "three"];
      View  : String_Vectors.Stable.Vector (Words'Access);
   begin
      for Word of reverse View loop
         Put (Word & ' ');
      end loop;
      Put_Line (View.Find_Index ("two")'Image);
      Words.Replace_Element (1, "four");
   exception
      when Program_Error => Put_Line ("Words cannot change");
   end;

   declare
      Members : aliased Integer_Sets.Set := [5, 3, 1];
      Club    : Integer_Sets.Stable.Set (Members'Access);
   begin
      Put_Line (Club.Contains (3)'Image & Club.First_Element'Image
                & Club.Element (Club.Ceiling (4))'Image);
      Members.Include (3);
      Members.Include (4);
   exception
      when Program_Error => Put_Line ("Members cannot be added");
   end;

   declare
      List : aliased Prices.Map (10);
   begin
      List.Insert ('a', 1);
      List.Insert ('b', 2);
      declare
         View : Prices.Stable.Map (List'Access);
      begin
         View ('b') := 22;
         for Position in View.Iterate loop
            Put (View.Key (Position)
                 & View.Element (Position)'Image & ' ');
         end loop;
         New_Line;
      end;
      List.Delete ('a');
      Put_Line (List.Length'Image);
   end;
end Views_And_Copies;
