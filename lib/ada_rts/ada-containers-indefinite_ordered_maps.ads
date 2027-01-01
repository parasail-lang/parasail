--  Ada.Containers.Indefinite_Ordered_Maps (RM A.18.13)

with Ada.Containers.Ordered_Maps;
generic package Ada.Containers.Indefinite_Ordered_Maps
  renames Ada.Containers.Ordered_Maps
  with Preelaborate;
