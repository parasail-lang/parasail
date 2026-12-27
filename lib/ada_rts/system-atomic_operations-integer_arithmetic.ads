--  System.Atomic_Operations.Integer_Arithmetic (RM C.6.4)

generic
   type Atomic_Type is range <> with Atomic;
package System.Atomic_Operations.Integer_Arithmetic
  with Pure, Nonblocking is

   procedure Atomic_Add
     (Item  : aliased in out Atomic_Type;
      Value : Atomic_Type);

   procedure Atomic_Subtract
     (Item  : aliased in out Atomic_Type;
      Value : Atomic_Type);

   function Atomic_Fetch_And_Add
     (Item  : aliased in out Atomic_Type;
      Value : Atomic_Type) return Atomic_Type;

   function Atomic_Fetch_And_Subtract
     (Item  : aliased in out Atomic_Type;
      Value : Atomic_Type) return Atomic_Type;

   function Is_Lock_Free (Item : aliased Atomic_Type) return Boolean;

end System.Atomic_Operations.Integer_Arithmetic;
