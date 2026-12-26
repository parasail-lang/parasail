--  Mistakes in generic units that are never instantiated
procedure Never_Instantiated is
   type T1 is range 1 .. 10;

   generic
      type Item is private;
      type Int is range <>;
      type Enum is (<>);
      type Lim is limited private;
      Max : Integer;
      with procedure Show (X : Item);
   package G is
      type Box is record
         X : Item;
         N : Int;
      end record;
      procedure P (B : in out Box; L1, L2 : in out Lim);
      Bad_Default : constant Item := 0;              --  not a number
   end G;

   package body G is
      procedure P (B : in out Box; L1, L2 : in out Lim) is
         E : Enum;
         I : Int := 3;
      begin
         B.X := B.X + 1;                             --  no "+" for Item
         B.N := B.N + 1;
         if B.X < B.X then                           --  no "<" for Item
            null;
         end if;
         if B.X = B.X then
            Show (B.X);
         end if;
         Show (B.N);                                 --  wrong type
         Show (B.X, 2);                              --  too many parameters
         Max := 3;                                   --  a constant
         E := 1;                                     --  not a number
         E := Enum'First;
         I := E;                                     --  wrong type
         I := T1'(3);                                --  wrong type
         B.Y := 3;                                   --  no such component
         Undeclared (B);                             --  not declared
      end P;
   end G;

   generic
      type T is private;
   function Twice (X : T) return T;
   function Twice (X : T) return T is
   begin
      return 2 * X;                                  --  no "*" for T
   end Twice;

   generic
      with package Inner is new G (<>);
   package Uses_G is
      A : Inner.Box;
      B : Inner.Bag;                                 --  no such type
   end Uses_G;
begin
   null;
end Never_Instantiated;
