procedure Places is
   package P is
      type Priv is private
        with Type_Invariant => Is_Ok (Priv);                       --  Right
      function Is_Ok (X : Priv) return Boolean;

      type Late is private;
      function Is_Ok (X : Late) return Boolean;

      type Twice is private
        with Type_Invariant => Is_Ok (Twice);                      --  Right
      function Is_Ok (X : Twice) return Boolean;

      type Untagged is private
        with Type_Invariant'Class => Is_Ok (Untagged);             --  Wrong
      function Is_Ok (X : Untagged) return Boolean;

      type Root is abstract tagged private
        with Type_Invariant'Class => Is_Ok (Root);                 --  Right
      function Is_Ok (X : Root) return Boolean;

      type Bad_Root is abstract tagged private
        with Type_Invariant => Is_Ok (Bad_Root);                   --  Wrong
      function Is_Ok (X : Bad_Root) return Boolean;

      type Shape is interface
        with Type_Invariant'Class => Is_Ok (Shape);                --  Right
      function Is_Ok (X : Shape) return Boolean is abstract;

      type Bad_Shape is interface
        with Type_Invariant => Is_Ok (Bad_Shape);                  --  Wrong
      function Is_Ok (X : Bad_Shape) return Boolean is abstract;

      type Visible is record
         N : Integer;
      end record
        with Type_Invariant => Visible.N > 0;                      --  Wrong

      type Count is range 0 .. 10
        with Type_Invariant => Count > 0;                          --  Wrong
      subtype Small is Integer
        with Type_Invariant => Small > 0;                          --  Wrong
   private
      type Priv is range 1 .. 10;
      function Is_Ok (X : Priv) return Boolean is (X > 1);
      type Late is range 1 .. 10
        with Type_Invariant => Is_Ok (Late);                       --  Right
      function Is_Ok (X : Late) return Boolean is (X > 1);
      type Twice is range 1 .. 10
        with Type_Invariant => Is_Ok (Twice);                      --  Wrong
      function Is_Ok (X : Twice) return Boolean is (X > 1);
      type Untagged is range 1 .. 10;
      function Is_Ok (X : Untagged) return Boolean is (X > 1);
      type Root is abstract tagged null record;
      function Is_Ok (X : Root) return Boolean is (True);
      type Bad_Root is abstract tagged null record;
      function Is_Ok (X : Bad_Root) return Boolean is (True);
   end P;

   package Second is
      type Late is new Integer
        with Type_Invariant => Late > 0;                           --  Wrong
      --  P.Late is another type
   end Second;
begin
   null;
end Places;
