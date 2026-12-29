--  Tagged private types, private extensions, private types as actual
--  parameters of instances, and expressions copied from within a package
with Ada.Text_IO; use Ada.Text_IO;
with Shapes; use Shapes;
with Ada.Containers.Vectors;
with Ada.Containers.Ordered_Maps;
procedure Views is
   type Wide_Shape is new Shape with record Extra : Integer; end record;

   generic
      type T is private;
   package Holders is
      type Holder is private;
      function Hold (X : T) return Holder;
      function Value (H : Holder) return T;
      Nothing : constant Holder;
   private
      type Holder is record Full : Boolean := False; X : T; end record;
      Nothing : constant Holder := (others => <>);
   end Holders;
   package body Holders is
      function Hold (X : T) return Holder is (True, X);
      function Value (H : Holder) return T is
        (if H.Full then H.X else raise Constraint_Error);
   end Holders;

   package Key_Vectors is new Ada.Containers.Vectors (Positive, Key);
   package Maps is new Ada.Containers.Ordered_Maps (Key, Square);
   package Key_Holders is new Holders (Key);
   use type Key_Holders.Holder;

   O : constant Wide_Shape := (Shape with Extra => 3);
   S : Square := Make (3);
   C : constant Shape'Class := S;
   V : Key_Vectors.Vector;
   M : Maps.Map;
   H : Key_Holders.Holder := Key_Holders.Hold (Next);
   type Table is array (1 .. 2, 1 .. 2) of Key;
   T : Table := (1 => (others => Default), 2 => (others => Next));
begin
   Put_Line (Area (S)'Image & Area (C)'Image & O.Extra'Image
     & Area (Shape (O))'Image);
   Put_Line (Show (Key_Of (S)) & Show (Next, 10) & Show (Next (Next)));
   V.Append (Default);
   V.Append (Next (Default));
   for K of V loop
      Put (Show (K));
   end loop;
   New_Line;
   M.Insert (Next, S);
   M.Insert (Default, Make (4));
   for Position in M.Iterate loop
      Put (Show (Maps.Key (Position))
        & Area (Maps.Element (Position))'Image);
   end loop;
   New_Line;
   Put_Line (Show (Key_Holders.Value (H))
     & Boolean'Image (H = Key_Holders.Nothing)
     & Boolean'Image (H = Key_Holders.Hold (Next)));
   T (1, 2) := T (2, 1);
   Put_Line (Show (T (1, 2), 0) & Boolean'Image (T (1, 1) < T (1, 2))
     & Boolean'Image (T = Table'(others => (others => Default))));
   S := Make (5);
   Put_Line (Boolean'Image (S in Square) & Boolean'Image (C in Square'Class)
     & Boolean'Image (Make (5) = S));
   Put_Line (Area (Shape'Class (S))'Image & Area (Shape'Class (O))'Image
     & Boolean'Image (Square'Class (C) = Square'Class (S)));
   declare
      package Arrays is
         type Pair is private;
         type Name is private;
      private
         type Pair is array (1 .. 2) of Integer;
         type Name is new String (1 .. 4);
      end Arrays;
      P : Arrays.Pair;
      N : Arrays.Name;
   begin
      Put_Line (Boolean'Image (Arrays.Pair'Size > 0)
        & Boolean'Image (P'Size = Arrays.Pair'Size)
        & Boolean'Image (N'Size = Arrays.Name'Size));
   end;
end Views;
