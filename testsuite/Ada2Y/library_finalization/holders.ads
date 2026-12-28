with More;
with Objs;
package Holders is
   generic
      Id : Integer;
   package Holder is
      Held : Objs.Obj;
   end Holder;

   package Unused is new Holder (11);
   --  Nothing refers to this, but it has an object to finalize
end Holders;
