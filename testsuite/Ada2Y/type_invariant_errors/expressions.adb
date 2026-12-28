procedure Expressions is
   package P is
      type Answer is new Boolean;

      type A is private with Type_Invariant => Test (A);           --  Right
      function Test (X : A) return Answer;

      type B is private with Type_Invariant => Length (B);         --  Wrong
      function Length (X : B) return Natural;

      type D is tagged private
        with Type_Invariant'Class => D.Count > 0 and then All_Fine (D);
      --  Right: a prefixed call, and a function of a class-wide type
      function Count (X : D) return Natural;
      function All_Fine (X : D'Class) return Boolean;

      type E is tagged private
        with Type_Invariant'Class => Tools.Is_Closed (E);          --  Wrong
      --  The function is not primitive
      type F is tagged private
        with Type_Invariant => Tools.Is_Closed (F);                --  Right
      package Tools is
         function Is_Closed (X : E) return Boolean;
         function Is_Closed (X : F) return Boolean;
      end Tools;

      type G is tagged private
        with Type_Invariant'Class => Count (G);                    --  Wrong
      function Count (X : G) return Natural;
   private
      type A is new Integer;
      type B is new Integer;
      type D is tagged null record;
      type E is tagged null record;
      type F is tagged null record;
      type G is tagged null record;
      function Test (X : A) return Answer is (Answer (X > 0));
   end P;

   package body P is
      function Length (X : B) return Natural is (Natural (X));
      function Count (X : D) return Natural is (1);
      function All_Fine (X : D'Class) return Boolean is (X.Count > 0);
      function Count (X : G) return Natural is (1);
      package body Tools is
         function Is_Closed (X : E) return Boolean is (True);
         function Is_Closed (X : F) return Boolean is (True);
      end Tools;
   end P;
begin
   null;
end Expressions;
