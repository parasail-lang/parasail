--  An expression function of a visible part can use a deferred constant
with Ada.Text_IO; use Ada.Text_IO;
procedure Deferred_In_Function is
   package P is
      type T is private;
      Zero : constant T;
      Size : constant Integer;
      function Start return T is (Zero);
      function Is_Zero (X : T) return Boolean is (X = Zero);
      function Twice (Factor : Integer := 2) return Integer
        is (Size * Factor);
      function Next (X : T) return T;
      function Value (X : T) return Integer;
   private
      type T is new Integer;
      Zero : constant T := 0;
      Size : constant Integer := 21;
      function Next (X : T) return T is (X + 1);
      function Value (X : T) return Integer is (Integer (X));
   end P;
   use P;

   generic
      type Item is private;
      Init : Item;
   package G is
      type Holder is private;
      Default : constant Holder;
      function Get (H : Holder := Default) return Item;
      function Is_Default (H : Holder) return Boolean is (H = Default);
   private
      type Holder is record
         Value : Item;
      end record;
      Default : constant Holder := (Value => Init);
      function Get (H : Holder := Default) return Item is (H.Value);
   end G;
   package I is new G (Integer, 7);
begin
   Put_Line (Value (Start)'Image & Is_Zero (Start)'Image
     & Is_Zero (Next (Start))'Image & Twice'Image & Twice (3)'Image);
   Put_Line (I.Get'Image & I.Is_Default (I.Default)'Image);
end Deferred_In_Function;
