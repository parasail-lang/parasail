--  Aggregates that do not fit the type, RM 4.3.5 (18-31)
with Ada.Containers.Vectors;
with Ada.Containers.Ordered_Sets;
with Ada.Containers.Ordered_Maps;
procedure Uses is
   package Vectors is new Ada.Containers.Vectors (Positive, Integer);
   package Sets is new Ada.Containers.Ordered_Sets (Integer);
   package Maps is new Ada.Containers.Ordered_Maps (Integer, Integer);
   type Plain is record
      X : Integer;
   end record;
   V : Vectors.Vector;
   S : Sets.Set;
   M : Maps.Map;
   P : Plain;
   A : array (1 .. 3) of Integer;
begin
   P := [];                                     -- ERROR
   S := (1, 2);                                 -- ERROR
   S := [1 => 2];                               -- ERROR
   S := [for I in 1 .. 3 use I => I];           -- ERROR
   S := [1, Unknown];                           -- ERROR
   S := [1, 2.5];                               -- ERROR
   M := [1, 2];                                 -- ERROR
   M := [1 => 2, 3];                            -- ERROR
   M := [1 => <>];                              -- ERROR
   M := [1 => 2, others => 3];                  -- ERROR
   V := [1 => 1, 3 => 3];                       -- ERROR
   V := [1 .. 3 => 1, 3 => 3];                  -- ERROR
   V := [for X of S => X, 4 => 1];              -- ERROR
   V := [for I in 1 .. 3 when I /= 2 => I, 4 => 1];     -- ERROR
   A := [for I in 1 .. 3 use I => I];           -- ERROR
   A := (for I in 1 .. 3 use I => I);           -- ERROR
   V := [for I in 1 .. 3 when I /= 2 => I];     -- ERROR
   V := [for X of V when X /= 2 => X];          -- OK
   M := [for X of S use X => 1, 5 => 6];        -- OK
end Uses;
