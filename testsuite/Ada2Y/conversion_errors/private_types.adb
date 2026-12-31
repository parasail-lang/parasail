--  Conversions between private and tagged types, and in an instance

procedure Private_Types is
   package P is
      type PA is tagged private;
      type PB is tagged private;
      type R is private;
      type S is private;
   private
      type PA is tagged null record;
      type PB is tagged null record;
      type R is record Y : Integer; end record;
      type S is new R;
      type Local is record Y : Integer; end record;
      function To_R (X : S) return R is (R (X));       --  OK
      function To_R (X : Local) return R is (R (X));   --  ERROR
   end P;

   type Ext is new P.PA with record X : Integer; end record;

   type Root is tagged record X : Integer; end record;

   generic
      type T is new Root with private;
      type E is (<>);
      type I is range <>;
   package G is
      X : T;
      A : Root := Root (X);             --  OK
      B : Root'Class := Root'Class (X); --  OK
      C : T := T (B);                   --  OK
      D : T := T (A);                   --  ERROR
      N : I := I (E'Pos (E'First));     --  OK
      M : I := I (E'First);             --  ERROR
   end G;

   PU : P.PA;
   PV : P.PB;
   RR : P.R;
   SS : P.S;
   EE : Ext;
   I  : Integer;
begin
   PU := P.PA (PV);           --  ERROR
   PU := P.PA (EE);           --  OK
   EE := Ext (P.PA'Class (PU));  --  OK
   EE := Ext (PU);            --  ERROR
   RR := P.R (SS);            --  ERROR
   RR := P.R (PU);            --  ERROR
   I := Integer (RR);         --  ERROR
   RR := P.R (I);             --  ERROR
end Private_Types;
