--  Type extension, dispatching, class-wide operations, interfaces,
--  extension aggregates, membership tests and tag conversions
with Ada.Tags;
with Ada.Text_IO; use Ada.Text_IO;
procedure Dispatching is
   package Animals is
      type Named is interface;
      function Name (N : Named) return String is abstract;

      type Animal is abstract tagged record
         Legs : Natural := 4;
      end record;
      function Sound (A : Animal) return String is abstract;
      function Describe (A : Animal) return String;
      procedure Lose_Leg (A : in out Animal);

      type Dog is new Animal and Named with null record;
      overriding function Sound (D : Dog) return String is ("woof");
      overriding function Name (D : Dog) return String is ("Rex");

      type Puppy is new Dog with record
         Age : Natural;
      end record;
      overriding function Sound (P : Puppy) return String;

      type Bird is new Animal with null record;
      overriding function Sound (B : Bird) return String is ("tweet");
      overriding procedure Lose_Leg (B : in out Bird) is null;
   end Animals;

   package body Animals is
      function Describe (A : Animal) return String is
        (Sound (Animal'Class (A)) & " on" & A.Legs'Image);
      procedure Lose_Leg (A : in out Animal) is
      begin
         A.Legs := A.Legs - 1;
      end Lose_Leg;
      function Sound (P : Puppy) return String is
        (Sound (Dog (P)) & "!" & P.Age'Image);
   end Animals;
   use Animals;

   type Animal_Access is access Animal'Class;
   type List is array (Positive range <>) of Animal_Access;

   procedure Greet (N : Named'Class) is
   begin
      Put_Line ("Hello " & N.Name);
   end Greet;

   D : constant Dog := (Legs => 4);
   Zoo : constant List :=
     (new Dog'(D), new Puppy'(D with Age => 1), new Bird'(Legs => 2));
begin
   for A of Zoo loop
      A.Lose_Leg;
      Put (A.Describe);
      if A.all in Dog'Class then
         Put (" dog");
      end if;
      if A.all in Puppy then
         Put (" aged" & Puppy (A.all).Age'Image);
      end if;
      if A.all in Named'Class then
         Put (" named " & Named'Class (A.all).Name);
      end if;
      New_Line;
   end loop;
   Greet (D);
   Greet (Puppy'(Legs => 3, Age => 2));
   declare
      use type Ada.Tags.Tag;
   begin
      Put_Line (Boolean'Image (Zoo (1)'Tag = Dog'Tag)
                & Boolean'Image (Zoo (2)'Tag = Dog'Tag));
      Put_Line (Dog (Zoo (3).all).Name);
   exception
      when Constraint_Error => Put_Line ("not a dog");
   end;
end Dispatching;
