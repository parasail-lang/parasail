--  Where predicates are checked (RM 3.2.4)
with Ada.Text_IO; use Ada.Text_IO;
with Ada.Assertions; use Ada.Assertions;
procedure Checks is

   subtype Even is Integer with Dynamic_Predicate => Even mod 2 = 0;
   subtype Small_Even is Even range 0 .. 10;
   subtype Multiple is Small_Even with Static_Predicate => Multiple /= 4;
   type Odd is new Integer with Dynamic_Predicate => Odd mod 2 = 1,
     Predicate_Failure => "not odd:" & Odd'Image;
   type Big_Odd is new Odd with Static_Predicate => Big_Odd > 10;

   package Pairs is
      type Pair is private;
      subtype Ordered_Pair is Pair with
        Dynamic_Predicate => Is_Ordered (Ordered_Pair);
      subtype Wide_Pair is Ordered_Pair with
        Dynamic_Predicate => Width (Wide_Pair) >= 3,
        Predicate_Failure => raise Constraint_Error with "narrow";
      function Make (Low, High : Integer) return Pair;
      function Is_Ordered (P : Pair) return Boolean;
      function Width (P : Pair) return Integer;
   private
      type Pair is record
         Low, High : Integer := 0;
      end record;
      function Make (Low, High : Integer) return Pair is ((Low, High));
      function Is_Ordered (P : Pair) return Boolean is (P.Low <= P.High);
      function Width (P : Pair) return Integer is (P.High - P.Low);
   end Pairs;
   use Pairs;

   function Id (X : Integer) return Integer is (X);

   type Kind is (By_Object, By_Assignment, By_Parameter, By_Result,
                 By_Conversion, By_Qualification, By_Component, By_Array,
                 By_Allocator);

   procedure Test (K : Kind; Value : Integer) is
      E : Even := 0;
      type Rec is record
         A, B : Even := 0;
      end record;
      type Arr is array (1 .. 2) of Even;
      type Ref is access Even;

      procedure P (X : Even) is
      begin
         null;
      end P;
      function F return Even is
      begin
         return Id (Value);
      end F;
   begin
      Put (K'Image & Value'Image & ": ");
      case K is
         when By_Object =>
            declare
               X : Even := Id (Value);
            begin
               E := X;
            end;
         when By_Assignment => E := Id (Value);
         when By_Parameter => P (Id (Value));
         when By_Result => E := F;
         when By_Conversion =>
            if Even (Id (Value)) = 0 then
               null;
            end if;
         when By_Qualification =>
            if Even'(Id (Value)) = 0 then
               null;
            end if;
         when By_Component =>
            declare
               R : Rec := (A => 0, B => Id (Value));
            begin
               R.A := R.B;
            end;
         when By_Array =>
            declare
               A : Arr := (0, Id (Value));
            begin
               A (1) := A (2);
            end;
         when By_Allocator =>
            declare
               R : Ref := new Even'(Id (Value));
            begin
               E := R.all;
            end;
      end case;
      Put_Line ("no exception");
   exception
      when Assertion_Error =>
         Put_Line ("Assertion_Error");
   end Test;

   procedure Test_Multiple (Value : Integer) is
      M : Multiple;
   begin
      Put ("Multiple" & Value'Image & ": ");
      M := Id (Value);
      Put_Line ("OK" & M'Image);
   exception
      when Constraint_Error => Put_Line ("Constraint_Error");
      when Assertion_Error => Put_Line ("Assertion_Error");
   end Test_Multiple;

   procedure Test_Odd (Value : Integer) is
      B : Big_Odd;
   begin
      Put ("Big_Odd" & Value'Image & ": ");
      B := Big_Odd (Id (Value));
      Put_Line ("OK" & B'Image);
   exception
      when E : Assertion_Error =>
         Put_Line
           (if Value mod 2 = 0 then "not odd" else "Assertion_Error");
   end Test_Odd;

   procedure Test_Pair (Low, High : Integer) is
      P : Ordered_Pair;
      W : Wide_Pair := Make (0, 9);
   begin
      Put ("Pair" & Low'Image & High'Image & ": ");
      P := Make (Low, High);
      Put ("ordered ");
      W := P;
      Put_Line ("wide" & Width (W)'Image);
   exception
      when Constraint_Error => Put_Line ("Constraint_Error");
      when Assertion_Error => Put_Line ("Assertion_Error");
   end Test_Pair;

begin
   for K in Kind loop
      Test (K, 4);
      Test (K, 5);
   end loop;
   for I in 2 .. 6 loop
      Test_Multiple (I);
   end loop;
   Test_Multiple (12);
   Test_Odd (8);
   Test_Odd (9);
   Test_Odd (12);
   Test_Odd (13);
   Test_Pair (1, 5);
   Test_Pair (1, 2);
   Test_Pair (2, 1);

   Put_Line ("Memberships");
   for I in 2 .. 6 loop
      Put_Line (I'Image & " " & Boolean'Image (I in Even) & " "
        & Boolean'Image (I in Multiple) & " "
        & Boolean'Image (I not in Small_Even) & " "
        & Boolean'Image (I in 3 | Multiple));
   end loop;
end Checks;
