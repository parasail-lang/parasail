package body Par.Kid is
   function Twice (X : T) return T is (2 * X);
   function Get (X : L) return Integer is
   begin
      if X.P /= null then return X.P.all; end if;
      return X.R.A;
   end Get;
   package body G is
      function Next (X : T) return T is
      begin
         return Y : T := X + 1 do
            if Y > Hidden then Y := T'Last - T'Last; end if;
         end return;
      end Next;
   end G;
   function Mk return U is (U'First);
   function Img (X : U) return String is (T'Image (T (X) + 3));
end Par.Kid;
