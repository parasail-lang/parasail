--  The view of the caller decides whether a formal parameter of mode "in out"
--  or "out" is constrained

with Ada.Text_IO; use Ada.Text_IO;

procedure Parameters is

   subtype Size is Natural range 0 .. 40;

   type Message (Length : Size := 0) is record
      Text : String (1 .. Length);
   end record;

   subtype Pair is Message (2);

   procedure Set (M : out Message; Text : String) is
   begin
      Put (if M'Constrained then "constrained: " else "unconstrained: ");
      M := (Text'Length, Text);
      Put_Line ('"' & M.Text & '"');
   exception
      when Constraint_Error =>
         Put_Line ("Constraint_Error");
   end Set;

   --  Passing it on

   procedure Pass_On (M : in out Message; Text : String) is
      procedure Nested is
      begin
         Set (M, Text);
      end Nested;
   begin
      Nested;
   end Pass_On;

   procedure Pass_Pair (P : in out Pair; Text : String) is
   begin
      Set (P, Text);
   end Pass_Pair;

   --  Two such parameters, in another order than in the call

   procedure Show_Two (A, B : in out Message; Between : Integer := 0) is
   begin
      Put_Line (A'Constrained'Image & B'Constrained'Image & Between'Image);
   end Show_Two;

   --  Other ways to call a subprogram

   type Setter is access procedure (M : out Message; Text : String);

   generic
      with procedure Do_Set (M : out Message; Text : String);
   procedure Set_Generic (M : in out Message; Text : String);

   procedure Set_Generic (M : in out Message; Text : String) is
   begin
      Do_Set (M, Text);
   end Set_Generic;

   procedure Set_Instance is new Set_Generic (Set);

   procedure Renamed_Set (M : out Message; Text : String) renames Set;

   --  A renaming and a formal subprogram only need mode conformance

   procedure Set_Pair (P : out Pair; Text : String) is
   begin
      P := (Text'Length, Text);
      Put_Line ("pair " & P.Text);
   exception
      when Constraint_Error =>
         Put_Line ("Constraint_Error for a pair");
   end Set_Pair;

   procedure Message_View (M : out Message; Text : String) renames Set_Pair;
   procedure Pair_View (P : out Pair; Text : String) renames Set;
   procedure Set_Pair_Instance is new Set_Generic (Set_Pair);

   --  Protected and task units

   protected type Guard (Step : Positive := 1) is
      procedure Set_It (M : out Message; Text : String);
      entry Set_Later (M : in out Message; Text : String);
   private
      Count : Natural := 0;
   end Guard;

   protected body Guard is
      procedure Set_It (M : out Message; Text : String) is
      begin
         Count := Count + Step;
         Set (M, Text);
      end Set_It;

      entry Set_Later (M : in out Message; Text : String) when Count > 0 is
      begin
         Set (M, Text);
      end Set_Later;
   end Guard;

   task Server is
      entry Set_It (M : in out Message; Text : String);
      entry Forward (1 .. 2) (M : in out Message; Text : String);
   end Server;

   task body Server is
   begin
      for I in 1 .. 2 loop
         accept Set_It (M : in out Message; Text : String) do
            requeue Forward (I);
         end Set_It;
         accept Forward (I) (M : in out Message; Text : String) do
            Set (M, Text);
         end Forward;
      end loop;
   end Server;

   Object : Guard;
   Free   : Message;
   Fixed  : Message (2) := (2, "--");
   Its_Setter : constant Setter := Set'Access;

   type Holder is record
      Free  : Message;
      Fixed : Message (2) := (2, "--");
   end record;
   type List is array (1 .. 2) of Message;

   Both  : Holder;
   Items : List;

   package Derivation is
      type Small is new Message;
      type Small_Pair is new Message (2);
   end Derivation;
   use Derivation;

   Small_Free  : Small;
   Small_Fixed : Small_Pair := (2, "--");

begin
   Put_Line ("Direct calls");
   Set (Free, "first");
   Set (Fixed, "ab");
   Set (Fixed, "abc");

   Put_Line ("Passed on");
   Pass_On (Free, "second");
   Pass_On (Fixed, "third");
   Free := (2, "xy");
   Pass_Pair (Free, "cd");
   Pass_Pair (Free, "cde");
   Show_Two (Free, Fixed);
   Show_Two (Between => 7, B => Free, A => Fixed);

   Put_Line ("Other calls");
   Its_Setter (Free, "by access value");
   Its_Setter (Fixed, "by access value");
   Set_Instance (Free, "formal");
   Set_Instance (Fixed, "formal");
   Renamed_Set (Free, "renamed");
   Renamed_Set (Fixed, "renamed");
   Free := (2, "xy");
   Message_View (Free, "ef");
   Message_View (Free, "efg");
   Pair_View (Free, "gh");
   Pair_View (Free, "ghi");
   Free := (2, "xy");
   Set_Pair_Instance (Free, "ij");

   Put_Line ("Concurrent units");
   Object.Set_It (Free, "protected");
   Object.Set_It (Fixed, "protected");
   Object.Set_Later (Free, "entry");
   Object.Set_Later (Fixed, "entry");
   Server.Set_It (Free, "requeued");
   Server.Set_It (Fixed, "requeued");

   Put_Line ("Parts of objects");
   Set (Both.Free, "component");
   Set (Both.Fixed, "component");
   Set (Items (2), "element");
   for Item of Items loop
      Set (Item, "loop");
   end loop;

   Put_Line ("Derived types");
   Set (Message (Small_Free), "conversion");
   Set (Message (Small_Fixed), "conversion");
   Put_Line (Small_Free.Text & Small_Fixed.Text);
end Parameters;
