--  Bounded containers and the attributes Input and Output, RM A.18.19 (12/3)
with Ada.Text_IO; use Ada.Text_IO;
with Ada.Streams.Stream_IO;
with Ada.Containers.Vectors;
with Ada.Containers.Bounded_Vectors;
with Ada.Containers.Hashed_Sets;
with Ada.Containers.Bounded_Hashed_Sets;
procedure Bounded_Input is
   use Ada.Containers;
   package SIO renames Ada.Streams.Stream_IO;
   function Hash (N : Integer) return Hash_Type is (Hash_Type (abs N mod 7));
   package V is new Vectors (Positive, Integer);
   package BV is new Bounded_Vectors (Positive, Integer);
   package S is new Hashed_Sets (Integer, Hash, "=");
   package BS is new Bounded_Hashed_Sets (Integer, Hash, "=");
   File : SIO.File_Type;
   A : V.Vector;
   B : BV.Vector (20);
   C : S.Set;
begin
   for I in 1 .. 4 loop
      A.Append (I);
      B.Append (I * 2);
      C.Insert (I * 3);
   end loop;
   SIO.Create (File, SIO.Out_File);
   V.Vector'Output (SIO.Stream (File), A);
   BV.Vector'Output (SIO.Stream (File), B);
   S.Set'Output (SIO.Stream (File), C);
   SIO.Reset (File, SIO.In_File);
   declare
      B2 : constant BV.Vector := BV.Vector'Input (SIO.Stream (File));
      A2 : constant V.Vector := V.Vector'Input (SIO.Stream (File));
      C2 : constant BS.Set := BS.Set'Input (SIO.Stream (File));
   begin
      Put_Line (B2.Length'Image & B2.Last_Element'Image);
      Put_Line (A2.Length'Image & A2.Last_Element'Image);
      Put_Line (C2.Length'Image & C2.Contains (12)'Image);
   end;
   SIO.Close (File);
end Bounded_Input;
