package Par is
   type T is private;
   type L is limited private;
   function Mk (N : Integer) return T;
   function Img (X : T) return String;
private
   type T is new Integer;
   type Rec is record A : Integer := 1; end record;
   type Ptr is access Integer; type L is record R : Rec; P : Ptr; end record;
   Hidden : constant T := 9;
end Par;
