package body System.Atomic_Operations.Test_And_Set is

   function Exchange
     (Item  : aliased in out Test_And_Set_Flag;
      Value : Test_And_Set_Flag) return Test_And_Set_Flag
     with Import, External_Name => "#atomic_object_exchange";

   function Atomic_Test_And_Set
     (Item : aliased in out Test_And_Set_Flag) return Boolean is
   begin
      return Exchange (Item, 1) /= 0;
   end Atomic_Test_And_Set;

   procedure Atomic_Clear (Item : aliased in out Test_And_Set_Flag) is
      --  With "Item := 0", which is an ordinary store in compiled code, another
      --  processor could see the flag cleared before what was stored earlier
      Previous : constant Test_And_Set_Flag := Exchange (Item, 0);
   begin
      null;
   end Atomic_Clear;

   function Is_Lock_Free (Item : aliased Test_And_Set_Flag) return Boolean is
     (True);

end System.Atomic_Operations.Test_And_Set;
