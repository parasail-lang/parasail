--  Conditional expressions of a class-wide type whose branches have
--  different specific types (RM 4.5.7)
with Ada.Text_IO; use Ada.Text_IO;
procedure Main is
   package Animals is
      type Named is interface;
      function Name (X : Named) return String is abstract;

      type Animal is new Named with record
         Legs : Integer := 4;
      end record;
      overriding function Name (X : Animal) return String;

      type Dog is new Animal with null record;
      overriding function Name (X : Dog) return String;

      type Bird is new Animal with record
         Wings : Integer := 2;
      end record;
      overriding function Name (X : Bird) return String;
      function Make (Legs : Integer) return Bird;

      type Duck is new Bird with null record;
      overriding function Name (X : Duck) return String;
      overriding function Make (Legs : Integer) return Duck;

      type Robot is new Named with null record;
      overriding function Name (X : Robot) return String;

      function Any return Animal'Class;
   end Animals;

   package body Animals is
      function Name (X : Animal) return String is ("animal");
      function Name (X : Dog) return String is ("dog");
      function Name (X : Bird) return String is
        ("bird" & X.Wings'Image);
      function Name (X : Duck) return String is ("duck");
      function Name (X : Robot) return String is ("robot");
      function Make (Legs : Integer) return Bird is (Legs, 3);
      function Make (Legs : Integer) return Duck is (Legs, 4);
      function Any return Animal'Class is (Dog'(Legs => 3));
   end Animals;
   use Animals;

   A : Animal;
   D : Dog;
   B : Bird := (Legs => 2, Wings => 2);
   U : Duck := (Legs => 2, Wings => 2);
   R : Robot;
   C : Animal'Class := B;

   procedure Show (X : Animal'Class) is
   begin
      Put_Line (X.Name & X.Legs'Image);
   end Show;

   procedure Show_Name (X : Named'Class) is
   begin
      Put_Line (X.Name);
   end Show_Name;

   function Choose (N : Integer) return Animal'Class is
     (case N is when 1 => D, when 2 => B, when 3 => U, when 4 => C,
                when others => A);
begin
   for Yes in Boolean loop
      Put_Line ("--" & Yes'Image);
      Show ((if Yes then D else B));
      Show ((if Yes then C else B));
      Show ((if not Yes then A elsif D.Legs = 4 then U else D));
      Show ((case Yes is when True => (if Yes then U else D),
                         when False => A));
      Show ((if Yes then Dog'(Legs => 5) else Bird'(Make (6))));
      Show_Name ((if Yes then Named'Class (D) else Named'Class (R)));
      begin
         Show ((if Yes then D elsif B.Legs = 2 then raise Program_Error
                else B));
      exception
         when Program_Error => Put_Line ("Program_Error");
      end;
   end loop;
   for N in 1 .. 5 loop
      Show (Choose (N));
   end loop;
   declare
      X : Animal'Class := (if A.Legs = 4 then U else D);
   begin
      Show (X);
      A := Animal (Any);     --  A conversion of a call without parameters
      Show (A);
   end;
end Main;
