--  A queue of limited length for passing items between tasks

generic
   type Item is private;
   Capacity : Positive;
package Bounded_Buffers is

   type Item_Array is array (Positive range 1 .. Capacity) of Item;

   protected type Buffer is
      entry Put (X : Item);
      --  Wait until there is room for X

      entry Get (X : out Item);
      --  Wait for an item, or for Close.  Raise End_Of_Data if there are no
      --  more items after Close.

      procedure Close;
      function Length return Natural;
   private
      Items  : Item_Array;
      First  : Positive := 1;
      Count  : Natural := 0;
      Closed : Boolean := False;
   end Buffer;

   End_Of_Data : exception;

end Bounded_Buffers;
