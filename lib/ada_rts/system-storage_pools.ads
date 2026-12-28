--  System.Storage_Pools (RM 13.11)
--  An allocator does not call Allocate, since the interpreter has its own
--  heap.

with Ada.Finalization;
with System.Storage_Elements;

package System.Storage_Pools
  with Nonblocking => False
is
   pragma Preelaborate;

   type Root_Storage_Pool is
     abstract new Ada.Finalization.Limited_Controlled with private;

   procedure Allocate
     (Pool                     : in out Root_Storage_Pool;
      Storage_Address          : out Address;
      Size_In_Storage_Elements : in Storage_Elements.Storage_Count;
      Alignment                : in Storage_Elements.Storage_Count)
     is abstract;

   procedure Deallocate
     (Pool                     : in out Root_Storage_Pool;
      Storage_Address          : in Address;
      Size_In_Storage_Elements : in Storage_Elements.Storage_Count;
      Alignment                : in Storage_Elements.Storage_Count)
     is abstract;

   function Storage_Size (Pool : Root_Storage_Pool)
     return Storage_Elements.Storage_Count is abstract;

private
   type Root_Storage_Pool is
     abstract new Ada.Finalization.Limited_Controlled with null record;
end System.Storage_Pools;
