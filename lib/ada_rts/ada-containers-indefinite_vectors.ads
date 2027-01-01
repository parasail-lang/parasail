--  Ada.Containers.Indefinite_Vectors (RM A.18.11)

with Ada.Containers.Vectors;
generic package Ada.Containers.Indefinite_Vectors
  renames Ada.Containers.Vectors
  with Preelaborate;
