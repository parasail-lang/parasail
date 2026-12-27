package body System.Atomic_Operations.Exchange is

   function Is_Lock_Free (Item : aliased Atomic_Type) return Boolean is
     (True);

end System.Atomic_Operations.Exchange;
