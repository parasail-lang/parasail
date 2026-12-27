package body System.Atomic_Operations.Modular_Arithmetic is

   --  All operations use this one.  If it fails, then another thread has
   --  changed Item, and Prior has got the new value.  The checks are done
   --  before that, so Item is not changed if there is an exception.

   function Compare_And_Exchange
     (Item    : aliased in out Atomic_Type;
      Prior   : aliased in out Atomic_Type;
      Desired : Atomic_Type) return Boolean
     with Import, External_Name => "#atomic_object_compare_and_exchange";

   procedure Atomic_Add
     (Item  : aliased in out Atomic_Type;
      Value : Atomic_Type) is
      Old : aliased Atomic_Type := Item;
   begin
      while not Compare_And_Exchange
        (Item, Old, Atomic_Type'(Old + Value))
      loop
         null;
      end loop;
   end Atomic_Add;

   procedure Atomic_Subtract
     (Item  : aliased in out Atomic_Type;
      Value : Atomic_Type) is
      Old : aliased Atomic_Type := Item;
   begin
      while not Compare_And_Exchange
        (Item, Old, Atomic_Type'(Old - Value))
      loop
         null;
      end loop;
   end Atomic_Subtract;

   function Atomic_Fetch_And_Add
     (Item  : aliased in out Atomic_Type;
      Value : Atomic_Type) return Atomic_Type is
      Old : aliased Atomic_Type := Item;
   begin
      while not Compare_And_Exchange
        (Item, Old, Atomic_Type'(Old + Value))
      loop
         null;
      end loop;
      return Old;
   end Atomic_Fetch_And_Add;

   function Atomic_Fetch_And_Subtract
     (Item  : aliased in out Atomic_Type;
      Value : Atomic_Type) return Atomic_Type is
      Old : aliased Atomic_Type := Item;
   begin
      while not Compare_And_Exchange
        (Item, Old, Atomic_Type'(Old - Value))
      loop
         null;
      end loop;
      return Old;
   end Atomic_Fetch_And_Subtract;

   function Is_Lock_Free (Item : aliased Atomic_Type) return Boolean is
     (True);

end System.Atomic_Operations.Modular_Arithmetic;
