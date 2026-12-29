package body Par is
   function Mk (N : Integer) return T is (T (N));
   function Img (X : T) return String is (X'Image);
end Par;
