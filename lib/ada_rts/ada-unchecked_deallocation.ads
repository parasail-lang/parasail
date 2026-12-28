--  Ada.Unchecked_Deallocation (RM 13.11.2)

generic
   type Object (<>) is limited private;
   type Name is access Object;
procedure Ada.Unchecked_Deallocation (X : in out Name)
  with Nonblocking;
pragma Preelaborate (Ada.Unchecked_Deallocation);
