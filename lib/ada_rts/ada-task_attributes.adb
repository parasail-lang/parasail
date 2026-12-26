package body Ada.Task_Attributes is

   type Node;
   type Link is access Node;
   type Node is record
      T     : Task_Id;
      Value : Attribute_Handle;
      Next  : Link;
   end record;

   First : Link;

   procedure Check (T : Task_Id) is
   begin
      if T = Null_Task_Id then
         raise Program_Error with "null Task_Id";
      elsif Is_Terminated (T) then
         raise Tasking_Error with "the task is terminated";
      end if;
   end Check;

   function Reference (T : Task_Id := Current_Task) return Attribute_Handle is
      N : Link := First;
   begin
      Check (T);
      while N /= null loop
         if N.T = T then
            return N.Value;
         end if;
         N := N.Next;
      end loop;
      First := new Node'(T, new Attribute'(Initial_Value), First);
      return First.Value;
   end Reference;

   function Value (T : Task_Id := Current_Task) return Attribute is
   begin
      return Reference (T).all;
   end Value;

   procedure Set_Value
     (Val : in Attribute;
      T   : in Task_Id := Current_Task) is
   begin
      Reference (T).all := Val;
   end Set_Value;

   procedure Reinitialize (T : in Task_Id := Current_Task) is
   begin
      Reference (T).all := Initial_Value;
   end Reinitialize;

end Ada.Task_Attributes;
