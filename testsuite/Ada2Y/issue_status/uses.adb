--  Features of AI22-0091-1 and AI22-0134-1, also in a generic unit with two
--  instances; and prefixed calls that Ada 2022 has already
with Ada.Containers.Vectors;
with Ada.Text_IO; use Ada.Text_IO;
with Values;
procedure Uses is

   package Plain is
      type Point is record
         X, Y : Integer := 1;
      end record;
      function Sum (P : Point) return Integer is (P.X + P.Y);
      procedure Move (P : in out Point; By : Integer);
      type Object is tagged record
         N : Integer := 5;
      end record;
      function Get (O : Object) return Integer is (O.N);
   end Plain;

   package body Plain is
      procedure Move (P : in out Point; By : Integer) is
      begin
         P.X := P.X + By;
      end Move;
   end Plain;

   generic
      Step : Integer;
   procedure Move_Twice (P : in out Plain.Point);

   procedure Move_Twice (P : in out Plain.Point) is
   begin
      P.Move (Step);
      P.Move (Step);
   end Move_Twice;

   procedure By_One is new Move_Twice (1);
   procedure By_Ten is new Move_Twice (10);

   protected Counter is
      procedure Increment;
      function Value return Integer;
   private
      N : Integer := 0;
   end Counter;

   protected body Counter is
      procedure Increment is
      begin
         N := N + 1;
      end Increment;
      function Value return Integer is (N);
   end Counter;

   package Vectors is new Ada.Containers.Vectors (Positive, Integer);

   P : Plain.Point;
   O : Plain.Object;
   V : Vectors.Vector := [1, 2];
   T : constant Values.Table := [1, 2, 3];
   U : constant Values.Table := ["ab" => 1];
begin
   By_One (P);
   By_Ten (P);
   Put_Line (Integer'Image (P.Sum));
   V.Append (O.Get);
   Counter.Increment;
   Put_Line (Integer'Image (V.Last_Element + Counter.Value));
   Put_Line (Integer'Image (Values.Sum (T)) & Integer'Image (Values.Sum (U)));
end Uses;
