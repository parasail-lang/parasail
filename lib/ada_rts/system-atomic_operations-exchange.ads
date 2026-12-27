--  System.Atomic_Operations.Exchange (RM C.6.2)

generic
   type Atomic_Type is private with Atomic;
package System.Atomic_Operations.Exchange
  with Pure, Nonblocking is

   function Atomic_Exchange
     (Item  : aliased in out Atomic_Type;
      Value : Atomic_Type) return Atomic_Type
     with Import, External_Name => "#atomic_object_exchange";

   function Atomic_Compare_And_Exchange
     (Item    : aliased in out Atomic_Type;
      Prior   : aliased in out Atomic_Type;
      Desired : Atomic_Type) return Boolean
     with Import, External_Name => "#atomic_object_compare_and_exchange";

   function Is_Lock_Free (Item : aliased Atomic_Type) return Boolean;

end System.Atomic_Operations.Exchange;
