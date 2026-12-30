--  An inherited operation may block if that of the parent does, whatever the
--  package of the derived type says (RM 9.5 (29/5))
procedure Inherited is
   package Slow is
      type Item is tagged null record;
      procedure Wait (X : Item);
   end Slow;
   package body Slow is
      procedure Wait (X : Item) is
      begin
         delay 0.0;
      end Wait;
   end Slow;

   package Other with Nonblocking is
      type Child is new Slow.Item with null record;
   end Other;

   X : Other.Child;

   procedure Try with Nonblocking is
   begin
      Other.Wait (X);   --  ERROR:
   end Try;
begin
   Try;
end Inherited;
