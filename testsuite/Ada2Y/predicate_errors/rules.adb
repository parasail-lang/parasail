--  Mistakes in predicates, RM 3.2.4 (15-28)
procedure Rules is
   G : Natural := 0;
   subtype Dyn is Integer range 0 .. G;
   function Is_OK (X : Integer) return Boolean is (X > G);

   --  These predicates are not static:
   subtype N1 is Integer with Static_Predicate => N1 mod 2 = 0;
   subtype N2 is Integer with Static_Predicate => N2 in Dyn;
   subtype N3 is Integer with Static_Predicate => N3 > Dyn'(8);
   subtype N4 is Integer with Static_Predicate => N4 = 1 or Is_OK (N4);
   type N5 is new Integer with Static_Predicate => 10 / N5 > 2;

   --  Only subtypes have predicates:
   V : Integer := 1 with Dynamic_Predicate => V > 0;
   procedure P (X : Integer) with Predicate_Failure => "wrong";
   procedure P (X : Integer) is null;
   subtype F is Integer with Predicate_Failure => "wrong";

   subtype S is Integer with Static_Predicate => S in 1 | 3;
   subtype D is Integer range 1 .. 9 with Dynamic_Predicate => D mod 2 = 0;
   subtype Sub is D range 1 .. 5;
   subtype E is Integer with Dynamic_Predicate => E > 1 and E in Loop_E;
   subtype Loop_E is E;

   type A1 is array (S range <>) of Integer;
   type A2 is array (D) of Integer;
   type A is array (Integer range <>) of Integer;
   X1 : Integer := S'First;
   X2 : Integer := Sub'Last;
   X3 : Integer range D'Range;
   Y1 : A (1 .. 10) := (S => 1, others => 2);
   Y2 : A (1 .. 10) := (D => 1, others => 2);
begin
   for I in S loop null; end loop;
   for I in D loop null; end loop;
   for I in Sub range 1 .. 3 loop null; end loop;
   if (for all I in Sub => I > 0) then null; end if;
end Rules;
