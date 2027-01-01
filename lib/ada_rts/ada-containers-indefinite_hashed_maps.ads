--  Ada.Containers.Indefinite_Hashed_Maps (RM A.18.12)

with Ada.Containers.Hashed_Maps;
generic package Ada.Containers.Indefinite_Hashed_Maps
  renames Ada.Containers.Hashed_Maps
  with Preelaborate;
