--  Ada.Strings.Fixed.Hash (RM A.4.9)

with Ada.Containers;
function Ada.Strings.Fixed.Hash
  (Key : String) return Containers.Hash_Type
  with Nonblocking;
pragma Preelaborate (Ada.Strings.Fixed.Hash);
