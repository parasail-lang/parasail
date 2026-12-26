package Numbers is
   type D is range 1 .. 100; function Twice (X : D) return D is (X * 2);
   type E is new D; function Mix (X : E; Y : D) return D is (D (X) + Y);
   type F is new E;
   type R is record A : Integer := 4;
   end record;
   function Get (X : R) return Integer is (X.A);
   type S is new R;
   function Both (X : S; Y : R) return Integer is (X.A * 10 + Y.A);
   type T is new S;
end Numbers;
