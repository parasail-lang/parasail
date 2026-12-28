--  Correct calls of the run-time library from subprograms with the aspect
--  Global
with Ada.Characters.Handling;
with Ada.Containers.Doubly_Linked_Lists;
with Ada.Containers.Indefinite_Ordered_Maps;
with Ada.Containers.Vectors;
with Ada.Numerics.Discrete_Random;
with Ada.Numerics.Elementary_Functions;
with Ada.Strings.Fixed;
with Ada.Strings.Unbounded;
with Ada.Text_IO; use Ada.Text_IO;
procedure Library_Use is
   package Ints is new Ada.Text_IO.Integer_IO (Integer);
   package Vectors is new Ada.Containers.Vectors (Positive, Integer);
   package Lists is new Ada.Containers.Doubly_Linked_Lists (Integer);
   package Maps is new Ada.Containers.Indefinite_Ordered_Maps
     (String, Integer);
   package Dice is new Ada.Numerics.Discrete_Random (Positive);
   use Ada.Strings.Unbounded;

   Gen   : Dice.Generator;
   Total : Integer := 0;

   procedure Say (S : String) with Global => in out all;
   procedure Say (S : String) is
   begin
      Put_Line (S);
      Ints.Put (S'Length, Width => 4);
      New_Line;
   end Say;

   --  The file is a parameter, so that only its mode is overridden.  Without
   --  Width and Base, the call of Put would read variables of Ints.
   procedure Say_To (File : File_Type; S : String)
     with Global => (overriding in out File; in out synchronized);
   procedure Say_To (File : File_Type; S : String) is
   begin
      Put_Line (File, S);
      Ints.Put (File, S'Length, Width => 4, Base => 10);
      New_Line (File);
   end Say_To;

   function Upper (S : String) return String with Global => null;
   function Upper (S : String) return String is
     (Ada.Characters.Handling.To_Upper (S));

   function Root (X : Float) return Float with Global => null;
   function Root (X : Float) return Float is
     (Ada.Numerics.Elementary_Functions.Sqrt (X));

   function Sum (V : Vectors.Vector) return Integer
     with Global => null;
   function Sum (V : Vectors.Vector) return Integer is
      Result : Integer := 0;
   begin
      if V.Is_Empty then
         return 0;
      end if;
      for I in V.First_Index .. V.Last_Index loop
         Result := Result + V.Element (I);
      end loop;
      return Result + Integer (V.Length);
   end Sum;

   function Head (L : Lists.List) return Integer with Global => null;
   function Head (L : Lists.List) return Integer is
     (if L.Is_Empty then 0 else L.First_Element);

   function Look (M : Maps.Map; Key : String) return Integer
     with Global => in all;
   function Look (M : Maps.Map; Key : String) return Integer is
      use type Maps.Cursor;
      C : constant Maps.Cursor := M.Find (Key);
   begin
      return (if C = Maps.No_Element then -1 else Maps.Element (C));
   end Look;

   procedure Fill (V : in out Vectors.Vector; N : Natural)
     with Global => in out synchronized;
   procedure Fill (V : in out Vectors.Vector; N : Natural) is
   begin
      V.Clear;
      for I in 1 .. N loop
         V.Append (I * I);
      end loop;
   end Fill;

   function Trimmed (N : Integer) return Unbounded_String
     with Global => in out synchronized;
   function Trimmed (N : Integer) return Unbounded_String is
     (To_Unbounded_String
        (Ada.Strings.Fixed.Trim (Integer'Image (N), Ada.Strings.Left)));

   procedure Roll is null
     with Global => (in out Gen, Total);

   procedure Throw with Global => (in out Gen, Total);
   procedure Throw is
   begin
      Total := Total + Dice.Random (Gen) mod 1;
   end Throw;

   V : Vectors.Vector;
   L : Lists.List;
   M : Maps.Map;
begin
   Say ("Hello");
   Say_To (Standard_Output, Upper ("again"));
   Fill (V, 4);
   Put_Line (Integer'Image (Sum (V)));
   L.Append (7);
   Put_Line (Integer'Image (Head (L)));
   M.Insert ("one", 1);
   Put_Line (Integer'Image (Look (M, "one") + Look (M, "two")));
   Put_Line (To_String (Trimmed (42)));
   Throw;
   Put_Line (Integer'Image (Total) & Integer'Image (Integer (Root (16.0))));
end Library_Use;
