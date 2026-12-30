package body Ada.Containers.Tampering is

   function Compare_And_Exchange
     (Item    : aliased in out Counter;
      Prior   : aliased in out Counter;
      Desired : Counter) return Boolean
     with Import, External_Name => "#atomic_object_compare_and_exchange";
   --  See System.Atomic_Operations.Integer_Arithmetic, which is not used
   --  because the call that it takes would double the cost of a reference

   procedure Check_Cursors (Counts : Tamper_Counts) is
   begin
      if Cursors_Prohibited (Counts) then
         raise Program_Error with
           "Tampering with cursors is prohibited, since there is an iterator "
           & "or a reference to an element";
      end if;
   end Check_Cursors;

   procedure Check_Elements (Counts : Tamper_Counts) is
   begin
      if Elements_Prohibited (Counts) then
         raise Program_Error with
           "Tampering with elements is prohibited, since there is a "
           & "reference to an element";
      end if;
   end Check_Elements;

   procedure Start
     (Object : in out Mark; Counts : Counts_Access;
      With_Elements : Boolean := False)
   is
      Old : aliased Counter;
   begin
      if With_Elements then
         Old := Counts.Elements;
         while not Compare_And_Exchange (Counts.Elements, Old, Old + 1) loop
            null;
         end loop;
      else
         Old := Counts.Cursors;
         while not Compare_And_Exchange (Counts.Cursors, Old, Old + 1) loop
            null;
         end loop;
      end if;
      Object.With_Elements := With_Elements;
      Object.Counts := Counts;
   end Start;

   procedure Start
     (Object : in out Reference_Mark; Counts : Counts_Access)
   is
      Old : aliased Counter := Counts.Elements;
   begin
      while not Compare_And_Exchange (Counts.Elements, Old, Old + 1) loop
         null;
      end loop;
      Object.Counts := Counts;
   end Start;

   overriding procedure Adjust (Object : in out Reference_Mark) is
   begin
      if Object.Counts /= null then
         Start (Object, Object.Counts);
      end if;
   end Adjust;

   procedure Stop (Object : in out Mark) is
      Counts : constant Counts_Access := Object.Counts;
      Old    : aliased Counter;
   begin
      if Counts = null then
         return;
      end if;
      Object.Counts := null;
      if Object.With_Elements then
         Old := Counts.Elements;
         while not Compare_And_Exchange (Counts.Elements, Old, Old - 1) loop
            null;
         end loop;
      else
         Old := Counts.Cursors;
         while not Compare_And_Exchange (Counts.Cursors, Old, Old - 1) loop
            null;
         end loop;
      end if;
   end Stop;

   overriding procedure Finalize (Object : in out Mark) is
   begin
      Stop (Object);
   end Finalize;

   overriding procedure Finalize (Object : in out Reference_Mark) is
      Counts : constant Counts_Access := Object.Counts;
      Old    : aliased Counter;
   begin
      if Counts /= null then
         Object.Counts := null;
         Old := Counts.Elements;
         while not Compare_And_Exchange (Counts.Elements, Old, Old - 1) loop
            null;
         end loop;
      end if;
   end Finalize;

end Ada.Containers.Tampering;
