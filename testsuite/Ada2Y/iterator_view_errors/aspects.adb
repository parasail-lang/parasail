--  Wrong values of the aspect Iterator_View
with Ada.Containers.Vectors;
with Ada.Iterator_Interfaces;
procedure Aspects is

   generic
      type Element is private;
   package Lists is
      type Cursor is private;
      function Has_Element (C : Cursor) return Boolean;
      package Iterators is new Ada.Iterator_Interfaces (Cursor, Has_Element);
      type Ref (Item : not null access constant Element) is null record
        with Implicit_Dereference => Item;

      type Plain is tagged null record
        with Iterator_View => View_1;                   --  ERROR: no indexing
      type View_1 (Base : not null access Plain) is tagged null record;

      type List_1 is tagged private
        with Constant_Indexing => Get, Default_Iterator => Iterate,
             Iterator_Element => Element,
             Iterator_View => Get;                      --  ERROR: not a type
      function Get (L : List_1; C : Cursor) return Ref;
      function Iterate (L : List_1)
        return Iterators.Forward_Iterator'Class;

      type List_2 is tagged private
        with Constant_Indexing => Get, Default_Iterator => Iterate,
             Iterator_Element => Element,
             Iterator_View => View_1;              --  ERROR: no iterator
      function Get (L : List_2; C : Cursor) return Ref;
      function Iterate (L : List_2)
        return Iterators.Forward_Iterator'Class;

      type List_3 is tagged private
        with Constant_Indexing => Get, Default_Iterator => Iterate,
             Iterator_Element => Element,
             Iterator_View => List_1;                  --  ERROR: discriminant
      function Get (L : List_3; C : Cursor) return Ref;
      function Iterate (L : List_3)
        return Iterators.Forward_Iterator'Class;
   private
      type Cursor is new Natural;
      type List_1 is tagged null record;
      type List_2 is tagged null record;
      type List_3 is tagged null record;
   end Lists;

begin
   null;
end Aspects;
