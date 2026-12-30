--  Stream attributes of containers.  Instances of the bounded and the
--  unbounded container can read what the other wrote (RM A.18.19 (12/3)).
with Ada.Text_IO; use Ada.Text_IO;
with Ada.Streams.Stream_IO;
with Ada.Containers.Vectors;
with Ada.Containers.Indefinite_Vectors;
with Ada.Containers.Bounded_Vectors;
with Ada.Containers.Doubly_Linked_Lists;
with Ada.Containers.Bounded_Doubly_Linked_Lists;
with Ada.Containers.Hashed_Maps;
with Ada.Containers.Bounded_Hashed_Maps;
with Ada.Containers.Indefinite_Ordered_Maps;
with Ada.Containers.Ordered_Sets;
with Ada.Containers.Bounded_Ordered_Sets;
with Ada.Containers.Multiway_Trees;
with Ada.Containers.Bounded_Multiway_Trees;
procedure Container_Streams is
   use Ada.Containers;
   package SIO renames Ada.Streams.Stream_IO;
   File : SIO.File_Type;

   procedure Start_Writing is
   begin
      SIO.Create (File, SIO.Out_File);
   end Start_Writing;
   procedure Start_Reading is
   begin
      SIO.Reset (File, SIO.In_File);
   end Start_Reading;
   procedure Finish (Name : String) is
   begin
      Put_Line (Name & (if SIO.End_Of_File (File) then "" else ", not at end"));
      SIO.Close (File);
   end Finish;
   function Stream return SIO.Stream_Access is (SIO.Stream (File));

   function Hash (N : Integer) return Hash_Type is (Hash_Type (abs N mod 7));

   type Rec is record
      Name : Character;
      N    : Integer;
   end record;

   package V is new Vectors (Positive, Rec);
   package BV is new Bounded_Vectors (Positive, Rec);
   package Names is new Indefinite_Vectors (Positive, String);
   package Nested is new Vectors (Positive, V.Vector, V."=");
   package L is new Doubly_Linked_Lists (Integer);
   package BL is new Bounded_Doubly_Linked_Lists (Integer);
   package HM is new Hashed_Maps (Integer, Character, Hash, "=");
   package BHM is new Bounded_Hashed_Maps (Integer, Character, Hash, "=");
   package OM is new Indefinite_Ordered_Maps (String, Integer);
   package OS is new Ordered_Sets (Integer);
   package BOS is new Bounded_Ordered_Sets (Integer);
   package T is new Multiway_Trees (Integer);
   package BT is new Bounded_Multiway_Trees (Integer);
   use type V.Vector, HM.Map, OM.Map, T.Tree, Names.Vector;
begin
   declare
      A, B : V.Vector;
      C : BV.Vector (5);
      D : BV.Vector (2);
   begin
      for I in 1 .. 3 loop
         A.Append (Rec'(Character'Val (64 + I), I));
      end loop;
      B.Append (Rec'('x', 0));
      Start_Writing;
      V.Vector'Write (Stream, A);
      V.Vector'Write (Stream, A);
      V.Vector'Write (Stream, V.Empty_Vector);
      Start_Reading;
      V.Vector'Read (Stream, B);
      BV.Vector'Read (Stream, C);
      Put_Line (Boolean'Image (A = B) & C.Length'Image & C.Capacity'Image
        & C.Last_Element.Name);
      B.Replace_Element (1, ('z', 9));   --  not shared with A
      Put_Line (A.First_Element.Name & B.First_Element.Name);
      V.Vector'Read (Stream, B);
      Put_Line (B.Is_Empty'Image);
      Finish ("vectors");

      Start_Writing;
      BV.Vector'Write (Stream, C);
      BV.Vector'Write (Stream, C);
      Start_Reading;
      V.Vector'Read (Stream, B);
      Put_Line (Boolean'Image (A = B));
      begin
         BV.Vector'Read (Stream, D);
         Put_Line ("no exception");
      exception
         when Capacity_Error => Put_Line ("Capacity_Error");
      end;
      SIO.Close (File);
   end;

   declare
      N1 : Names.Vector;
      G : Nested.Vector;
      A : V.Vector;
   begin
      N1.Append ("one");
      N1.Append ("");
      N1.Append ("three");
      A.Append (Rec'('q', 8));
      G.Append (A);
      G.Append (V.Empty_Vector);
      Start_Writing;
      Names.Vector'Output (Stream, N1);
      Nested.Vector'Output (Stream, G);
      Start_Reading;
      declare
         N2 : constant Names.Vector := Names.Vector'Input (Stream);
         H : constant Nested.Vector := Nested.Vector'Input (Stream);
      begin
         Put_Line (Boolean'Image (N1 = N2) & N2.Last_Element
           & H.Length'Image & H.First_Element.First_Element.N'Image);
      end;
      Finish ("Input and Output");
   end;

   declare
      A : L.List;
      B : BL.List (4);
      M1, M2 : HM.Map;
      M3 : BHM.Map (10, 11);
      O1, O2 : OM.Map;
   begin
      for I in 1 .. 4 loop
         A.Append (I * I);
         M1.Insert (I, Character'Val (96 + I));
         O1.Insert ((1 .. I => '*'), I);
      end loop;
      Start_Writing;
      L.List'Write (Stream, A);
      HM.Map'Write (Stream, M1);
      HM.Map'Write (Stream, M1);
      OM.Map'Write (Stream, O1);
      Start_Reading;
      BL.List'Read (Stream, B);
      HM.Map'Read (Stream, M2);
      BHM.Map'Read (Stream, M3);
      OM.Map'Read (Stream, O2);
      Put_Line (B.Last_Element'Image & Boolean'Image (M1 = M2)
        & M3.Element (3) & M3.Length'Image & Boolean'Image (O1 = O2));
      Finish ("lists and maps");
   end;

   declare
      A : OS.Set;
      B : BOS.Set (3);
      T1, T2 : T.Tree;
      T3 : BT.Tree (9);
   begin
      for I in reverse 1 .. 3 loop
         A.Insert (I);
      end loop;
      T1.Append_Child (T1.Root, 1);
      T1.Append_Child (T1.Root, 2);
      T1.Append_Child (T.First_Child (T1.Root), 11);
      T1.Append_Child (T.First_Child (T1.Root), 12);
      T1.Append_Child (T.First_Child (T.First_Child (T1.Root)), 111);
      Start_Writing;
      OS.Set'Write (Stream, A);
      T.Tree'Write (Stream, T1);
      Start_Reading;
      BOS.Set'Read (Stream, B);
      T.Tree'Read (Stream, T2);
      Put_Line (B.Length'Image & B.Last_Element'Image
        & Boolean'Image (T1 = T2) & T.Child_Count (T2.Root)'Image);
      Finish ("sets and trees");

      Start_Writing;
      T.Tree'Write (Stream, T1);
      Start_Reading;
      BT.Tree'Read (Stream, T3);
      for E of T3 loop
         Put (E'Image);
      end loop;
      New_Line;
      Finish ("bounded tree");
   end;

   declare
      A : V.Vector;
      C : V.Cursor;
   begin
      Start_Writing;
      V.Cursor'Write (Stream, A.First);
      Put_Line ("no exception");
   exception
      when Program_Error =>
         Put_Line ("Program_Error");
         SIO.Close (File);
   end;
end Container_Streams;
