with System.Atomic_Operations.Integer_Arithmetic;

package body Ada.Containers.Tampering is

   package Arithmetic is new
     System.Atomic_Operations.Integer_Arithmetic (Counter);

   procedure Check_Cursors (Counts : Tamper_Counts) is
   begin
      if Counts.Marks /= 0 then
         raise Program_Error with
           "Tampering with cursors is prohibited, since there is an iterator "
           & "or a reference to an element";
      end if;
   end Check_Cursors;

   procedure Check_Elements (Counts : Tamper_Counts) is
   begin
      if Counts.Elements /= 0 then
         raise Program_Error with
           "Tampering with elements is prohibited, since there is a "
           & "reference to an element";
      end if;
   end Check_Elements;

   procedure Start
     (Object : in out Mark; Counts : Counts_Access;
      With_Elements : Boolean := False) is
   begin
      if With_Elements then
         Arithmetic.Atomic_Add (Counts.Elements, 1);
      end if;
      Arithmetic.Atomic_Add (Counts.Marks, 1);
      Object.With_Elements := With_Elements;
      Object.Counts := Counts;
   end Start;

   overriding procedure Finalize (Object : in out Mark) is
      Counts : constant Counts_Access := Object.Counts;
   begin
      if Counts /= null then
         Object.Counts := null;
         Arithmetic.Atomic_Subtract (Counts.Marks, 1);
         if Object.With_Elements then
            Arithmetic.Atomic_Subtract (Counts.Elements, 1);
         end if;
      end if;
   end Finalize;

end Ada.Containers.Tampering;
