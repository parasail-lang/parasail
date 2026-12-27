--  System.Atomic_Operations.Test_And_Set (RM C.6.3)

package System.Atomic_Operations.Test_And_Set
  with Pure, Nonblocking is

   type Test_And_Set_Flag is mod 2 ** 8
     with Atomic, Default_Value => 0, Size => 8;

   function Atomic_Test_And_Set
     (Item : aliased in out Test_And_Set_Flag) return Boolean;

   procedure Atomic_Clear (Item : aliased in out Test_And_Set_Flag);

   function Is_Lock_Free (Item : aliased Test_And_Set_Flag) return Boolean;

end System.Atomic_Operations.Test_And_Set;
