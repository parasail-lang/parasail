--  Stable_Properties'Class, RM 7.3.4 (29/5): interfaces, abstract property
--  functions, and several levels of derivation

with Ada.Assertions; use Ada.Assertions;
with Ada.Text_IO; use Ada.Text_IO;
procedure Class_Wide is

   package Shapes is
      type Shape is interface
        with Stable_Properties'Class => (Sides, Name_Of);
      function Sides (S : Shape) return Natural is abstract;
      function Name (S : Shape) return Character is abstract
        with Global => null;
      --  Otherwise its postcondition would call Name_Of, which calls Name
      function Name_Of (S : Shape'Class) return Character is (S.Name);
      procedure Scale (S : in out Shape; By : Positive) is abstract;
      procedure Turn (S : in out Shape) is null;
      procedure Rename (S : in out Shape; To : Character) is abstract
        with Post'Class => Name_Of (S) = To;
      procedure Cut (S : in out Shape) is abstract
        with Stable_Properties'Class => (not Sides);
   end Shapes;

   package Polygons is
      type Polygon is abstract new Shapes.Shape with record
         Count  : Natural := 4;
         Letter : Character := 'P';
         Length : Natural := 1;
         Bug    : Natural := 0;    --  Which mistake to make
      end record;
      procedure Mistake (P : in out Polygon'Class);
      function Sides (P : Polygon) return Natural is (P.Count);
      function Name (P : Polygon) return Character is (P.Letter);
      procedure Scale (P : in out Polygon; By : Positive);
      procedure Rename (P : in out Polygon; To : Character);
      procedure Cut (P : in out Polygon);
      function Area (P : Polygon) return Natural is abstract;
   end Polygons;

   package body Polygons is
      procedure Mistake (P : in out Polygon'Class) is
      begin
         if P.Bug = 1 then
            P.Count := P.Count + 1;
         elsif P.Bug = 2 then
            P.Letter := Character'Succ (P.Letter);
         end if;
      end Mistake;
      procedure Scale (P : in out Polygon; By : Positive) is
      begin
         P.Length := P.Length * By;
         Mistake (P);
      end Scale;
      procedure Rename (P : in out Polygon; To : Character) is
      begin
         P.Letter := To;
         Mistake (P);
      end Rename;
      procedure Cut (P : in out Polygon) is
      begin
         P.Count := P.Count + 1;
         Mistake (P);
      end Cut;
   end Polygons;

   package Squares is
      type Square is new Polygons.Polygon with record
         Extra : Natural := 0;
      end record
        with Stable_Properties       => (Sides),
             Stable_Properties'Class => (Area);
      --  Cut is inherited, and the specific property Sides applies to it:
      --  its aspect excludes only the class-wide one.  So it always fails.
      function Sides (S : Square) return Natural is (S.Count + S.Extra);
      function Area (S : Square) return Natural is (S.Length ** 2);
      procedure Turn (S : in out Square);
      procedure Scale (S : in out Square; By : Positive)
        with Stable_Properties'Class => (not Area);
      procedure Swap (S : in out Square);
      procedure Paint (S : in out Square);
   end Squares;

   package body Squares is
      procedure Turn (S : in out Square) is
      begin
         S.Mistake;
         if S.Bug = 3 then
            S.Length := S.Length + 1;
         end if;
      end Turn;
      procedure Scale (S : in out Square; By : Positive) is
      begin
         S.Length := S.Length * By;
         S.Mistake;
      end Scale;
      procedure Swap (S : in out Square) is
      begin
         S.Count := S.Count - 1;
         S.Extra := S.Extra + 1;
      end Swap;
      procedure Paint (S : in out Square) is
      begin
         S.Letter := 'x';
         S.Mistake;
      end Paint;
   end Squares;

   --  The policy at the declaration of the operation matters

   package Unchecked is
      pragma Assertion_Policy (Ignore);
      type T is tagged record
         A : Integer := 0;
      end record
        with Stable_Properties'Class => (Value);
      function Value (X : T) return Integer is (X.A);
      procedure Change (X : in out T);
      pragma Assertion_Policy (Check);
      procedure Change_2 (X : in out T);
      type T2 is new T with null record;
      procedure Change (X : in out T2);
   end Unchecked;

   package body Unchecked is
      procedure Change (X : in out T) is
      begin
         X.A := X.A + 1;
      end Change;
      procedure Change_2 (X : in out T) is
      begin
         X.A := X.A + 1;
      end Change_2;
      procedure Change (X : in out T2) is
      begin
         X.A := X.A + 1;
      end Change;
   end Unchecked;

   --  Explicit calls of an abstract function for a null procedure

   package Flat is
      type Flat_Shape is interface;
      function Sides (S : Flat_Shape) return Natural is abstract;
      procedure Flip (S : in out Flat_Shape) is null
        with Post'Class => S.Sides = Sides (S)'Old;
      type Tile is new Flat_Shape with record
         Count : Natural := 4;
      end record;
      function Sides (T : Tile) return Natural is (T.Count);
      type Bad_Tile is new Tile with null record;
      procedure Flip (T : in out Bad_Tile);
   end Flat;

   package body Flat is
      procedure Flip (T : in out Bad_Tile) is
      begin
         T.Count := T.Count + 1;
      end Flip;
   end Flat;

   procedure Test (Bug : Natural) is
      S : Squares.Square;
      procedure Try (What : String; Action : access procedure) is
      begin
         S := (others => <>);
         S.Bug := Bug;
         Action.all;
         Put_Line ("  " & What & ": no check has failed");
      exception
         when Assertion_Error => Put_Line ("  " & What & ": Assertion_Error");
      end Try;
      procedure Turn is begin S.Turn; end Turn;
      procedure Scale is begin S.Scale (3); end Scale;
      procedure Scale_Any is
      begin
         Shapes.Shape'Class (S).Scale (3);
      end Scale_Any;
      procedure Rename is begin S.Rename ('A'); end Rename;
      procedure Cut is begin S.Cut; end Cut;
      procedure Swap is begin S.Swap; end Swap;
      procedure Paint is begin S.Paint; end Paint;
   begin
      Put_Line (case Bug is when 0 => "No mistake",
                            when 1 => "The number of sides changes",
                            when 2 => "The name changes",
                            when others => "The area changes");
      Try ("Turn", Turn'Access);
      Try ("Scale", Scale'Access);
      Try ("Scale, dispatching", Scale_Any'Access);
      Try ("Rename", Rename'Access);
      Try ("Cut", Cut'Access);
      Try ("Swap", Swap'Access);
      Try ("Paint", Paint'Access);
   end Test;

   X  : Unchecked.T;
   X2 : Unchecked.T2;
   Good : Flat.Tile;
   Bad  : Flat.Bad_Tile;
begin
   for Bug in 0 .. 3 loop
      Test (Bug);
   end loop;
   Put_Line ("Assertion policies");
   X.Change;
   Put_Line ("  no check at Change");
   X2.Change;
   Put_Line ("  nor at the overriding one, which inherits the postcondition");
   begin
      X.Change_2;
      Put_Line ("  Change_2: no check has failed");
   exception
      when Assertion_Error => Put_Line ("  Change_2: Assertion_Error");
   end;
   Put_Line ("Null procedure of an interface");
   Good.Flip;
   Put_Line ("  no check has failed");
   begin
      Bad.Flip;
      Put_Line ("  overridden: no check has failed");
   exception
      when Assertion_Error => Put_Line ("  overridden: Assertion_Error");
   end;
end Class_Wide;
