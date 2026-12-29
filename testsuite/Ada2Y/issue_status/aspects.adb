--  Aspects that are permitted by AI22-0036-1, AI22-0059-1 and AI22-0136-1, and
--  similar ones that Ada 2022 has already
with Ada.Text_IO; use Ada.Text_IO;
procedure Aspects is

   package P is
      type Small is range 1 .. 10 with Default_Value => Small'Last;
      type Other is range 1 .. 10 with Default_Value => 7;
      type Third is range 1 .. 10
        with Default_Value => Third'Val (Small'Pos (Small'First) + 1);
      type Fourth is new Integer with Default_Value => Small'Pos (Small'Last);

      type Handle is limited private with Parallel_Calls;
      procedure Use_It (H : Handle) with Parallel_Calls;

      type Pair is record
         A, B : Integer := 4;
      end record
        with Constant_Indexing => Get;
      function Get (X : Pair; I : Integer) return Integer is
        (if I = 1 then X.A else X.B);

      type Object is tagged record
         N : Integer := 6;
      end record
        with Constant_Indexing => Get;
      function Get (X : Object; I : Integer) return Integer is (X.N * I);

      type Hidden is tagged private with Constant_Indexing => Get;
      function Get (X : Hidden; I : Integer) return Integer;
   private
      type Handle is limited null record;
      type Hidden is tagged null record;
      function Get (X : Hidden; I : Integer) return Integer is (I);
   end P;

   package body P is
      procedure Use_It (H : Handle) is null;
   end P;

   A : P.Small;
   B : P.Other;
   C : P.Third;
   D : P.Fourth;
   X : P.Pair;
   Y : P.Object;
   Z : P.Hidden;
begin
   Put_Line (A'Image & B'Image & C'Image & D'Image);
   Put_Line (Integer'Image (X (1) + 1) & Integer'Image (Y (2))
             & Integer'Image (Z (3)));
end Aspects;
