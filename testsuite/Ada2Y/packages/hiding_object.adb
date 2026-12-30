--  An object hides the enclosing package of the same name
with Ada.Text_IO; use Ada.Text_IO;
procedure Hiding_Object is
   package L is
      type R is record Next : Integer; end record;
      type R_Ptr is access R;
      type D is record First : R_Ptr; end record;
      function Next (X : Integer) return Integer;
      function Get return Integer;
      function Get2 return Integer;
   end L;
   package body L is
      function Next (X : Integer) return Integer is (X);
      function Get return Integer is
         L : R := (Next => 5);
         Y : constant Integer := L.Next;
      begin
         return Y;
      end Get;
      function Get2 return Integer is
         L : R_Ptr := new R'(Next => 6);
      begin
         while L /= null loop
            if L.Next = 7 then L := null; else L.Next := 7; end if;
         end loop;
         return Next (3);
      end Get2;
   end L;
begin
   Put_Line (L.Get'Image & L.Get2'Image);
end Hiding_Object;
