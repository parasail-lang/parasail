--  A generic linked list with access types

with Ada.Text_IO; use Ada.Text_IO;
with Ada.Unchecked_Deallocation;

procedure Linked_List is

   generic
      type Item is private;
      with function "<" (Left, Right : Item) return Boolean is <>;
   package Sorted_Lists is
      type List is limited private;
      procedure Insert (L : in out List; Value : Item);
      procedure Clear (L : in out List);
      function Length (L : List) return Natural;
      generic
         with procedure Visit (Value : Item);
      procedure For_Each (L : List);
   private
      type Node;
      type Link is access Node;
      type Node is record
         Value : Item;
         Next  : Link;
      end record;
      type List is limited record
         First : Link;
      end record;
   end Sorted_Lists;

   package body Sorted_Lists is

      procedure Free is new Ada.Unchecked_Deallocation (Node, Link);

      procedure Insert (L : in out List; Value : Item) is
         Current  : Link := L.First;
         Previous : Link;
      begin
         while Current /= null and then Current.Value < Value loop
            Previous := Current;
            Current := Current.Next;
         end loop;
         if Previous = null then
            L.First := new Node'(Value, Current);
         else
            Previous.Next := new Node'(Value => Value, Next => Current);
         end if;
      end Insert;

      procedure Clear (L : in out List) is
         Old : Link;
      begin
         while L.First /= null loop
            Old := L.First;
            L.First := L.First.all.Next;
            Free (Old);
         end loop;
      end Clear;

      function Length (L : List) return Natural is
         Result  : Natural := 0;
         Current : Link := L.First;
      begin
         while Current /= null loop
            Result := Result + 1;
            Current := Current.Next;
         end loop;
         return Result;
      end Length;

      procedure For_Each (L : List) is
         Current : Link := L.First;
      begin
         while Current /= null loop
            Visit (Current.Value);
            Current := Current.Next;
         end loop;
      end For_Each;

   end Sorted_Lists;

   package Integer_Lists is new Sorted_Lists (Integer);

   procedure Print (Value : Integer) is
   begin
      Put (Integer'Image (Value));
   end Print;

   procedure Print_All is new Integer_Lists.For_Each (Print);

   L : Integer_Lists.List;

begin
   for I in 1 .. 7 loop
      Integer_Lists.Insert (L, I * 5 mod 8);
   end loop;
   Print_All (L);
   New_Line;
   Put_Line (Natural'Image (Integer_Lists.Length (L)));
   Integer_Lists.Clear (L);
   Put_Line (Natural'Image (Integer_Lists.Length (L)));
end Linked_List;
