package Par.Kid is
   function Twice (X : T) return T;
   function Get (X : L) return Integer;
   Nine : constant T;
   generic package G is
      function Next (X : T) return T;
   end G;
   type U is private;
   function Mk return U;
   function Img (X : U) return String;
private
   Nine : constant T := Hidden;
   type U is new T range 1 .. 100;
end Par.Kid;
