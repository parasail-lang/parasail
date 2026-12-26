--  Access types: lists, access to objects and to subprograms

with Ada.Text_IO; use Ada.Text_IO;
with Ada.Unchecked_Deallocation;
procedure Access_Types is
   type Cell;
   type List is access Cell;
   type Cell is record
      Value : Integer;
      Next : List;
   end record;
   procedure Free is new Ada.Unchecked_Deallocation (Cell, List);

   type Int_Ref is access all Integer;
   type Operation is access function (X, Y : Integer) return Integer;

   procedure Prepend (L : in out List; Value : Integer) is
   begin
      L := new Cell'(Value, L);
   end Prepend;

   procedure Reverse_List (L : in out List) is
      Result, Next : List;
   begin
      while L /= null loop
         Next := L.Next;
         L.Next := Result;
         Result := L;
         L := Next;
      end loop;
      L := Result;
   end Reverse_List;

   function Fold (L : List; Op : Operation; Start : Integer) return Integer is
     (if L = null then Start
      else Op.all (L.Value, Fold (L.Next, Op, Start)));

   function Add (X, Y : Integer) return Integer is (X + Y);
   function Multiply (X, Y : Integer) return Integer is (X * Y);

   procedure For_Each
     (L : List; Process : not null access procedure (X : in out Integer)) is
      C : List := L;
   begin
      while C /= null loop
         Process (C.Value);
         C := C.Next;
      end loop;
   end For_Each;

   L, First : List;
   N : aliased Integer := 5;
   R : constant Int_Ref := N'Access;
   Calls : Natural := 0;

   procedure Double (X : in out Integer) is
   begin
      X := X * 2;
      Calls := Calls + 1;
   end Double;

   procedure Print (X : in out Integer) is
   begin
      Put (X'Image);
   end Print;

   Ops : constant array (1 .. 2) of Operation :=
     (Add'Access, Multiply'Access);
begin
   for I in 1 .. 4 loop
      Prepend (L, I);
   end loop;
   For_Each (L, Print'Access);
   Reverse_List (L);
   For_Each (L, Double'Access);
   For_Each (L, Print'Access);
   New_Line;
   for Op of Ops loop
      Put (Fold (L, Op, 1)'Image);
   end loop;
   Put_Line (Calls'Image);
   R.all := R.all + 1;
   Put_Line (N'Image);
   while L /= null loop
      First := L;
      L := L.Next;
      Free (First);
   end loop;
   Put_Line (Boolean'Image (First = null));
   begin
      Put_Line (L.Value'Image);
   exception
      when Constraint_Error => Put_Line ("null dereference");
   end;
end Access_Types;
