--  Which checks are added to the specific postcondition, RM 7.3.4 (28/5)

with Ada.Assertions; use Ada.Assertions;
with Ada.Text_IO; use Ada.Text_IO;
procedure Specific is

   generic
      with procedure Call;
   procedure Try (What : String);
   procedure Try (What : String) is
   begin
      Call;
      Put_Line (What & ": no check has failed");
   exception
      when Assertion_Error => Put_Line (What & ": Assertion_Error");
   end Try;

   --  Overloaded and hidden names, and other uses of the names

   package Tanks is
      type Tank is tagged record
         Size  : Natural := 10;
         Level : Natural := 5;
      end record
        with Stable_Properties => (Capacity);
      function Capacity (T : Tank) return Natural is (T.Size);
      function Capacity (Name : String) return Natural is (Name'Length);
      function Capacity (T : Tank; Factor : Natural) return Natural is
        (T.Size * Factor);

      type Holder is record
         Capacity : Natural := 3;
      end record;

      --  In these, the postcondition does not mention the function
      procedure Text (T : in out Tank)
        with Post => Capacity ("abc") = 3;
      procedure Two (T : in out Tank)
        with Post => Capacity (T, 0) = 0;
      procedure Component (T : in out Tank; H : in out Holder)
        with Post => H.Capacity = 3;
      procedure Parameter (T : in out Tank; Capacity : Natural)
        with Post => Capacity > 0;

      --  In these it does
      procedure Direct (T : in out Tank)
        with Post => Capacity (T) > 0;
      procedure Prefixed (T : in out Tank)
        with Post => T.Capacity > 0;
      procedure Expanded (T : in out Tank)
        with Post => (if T.Level > 100 then Tanks.Capacity (T) = 0);

      procedure Two_Tanks (A, B : in out Tank; Which : Positive);
      procedure Whole_Class (T : in out Tank'Class);  --  not primitive
      function Next (T : in out Tank) return Natural;
      procedure By_Access (T : access Tank);
   end Tanks;

   package body Tanks is
      procedure Text (T : in out Tank) is
      begin
         T.Size := T.Size + 1;
      end Text;
      procedure Two (T : in out Tank) is
      begin
         T.Size := T.Size + 1;
      end Two;
      procedure Component (T : in out Tank; H : in out Holder) is
      begin
         T.Size := T.Size + 1;
      end Component;
      procedure Parameter (T : in out Tank; Capacity : Natural) is
      begin
         T.Size := T.Size + 1;
      end Parameter;
      procedure Direct (T : in out Tank) is
      begin
         T.Size := T.Size + 1;
      end Direct;
      procedure Prefixed (T : in out Tank) is
      begin
         T.Size := T.Size + 1;
      end Prefixed;
      procedure Expanded (T : in out Tank) is
      begin
         T.Size := T.Size + 1;
      end Expanded;
      procedure Two_Tanks (A, B : in out Tank; Which : Positive) is
      begin
         if Which = 1 then
            A.Size := A.Size + 1;
         elsif Which = 2 then
            B.Size := B.Size + 1;
         end if;
      end Two_Tanks;
      procedure Whole_Class (T : in out Tank'Class) is
      begin
         T.Size := T.Size + 1;
      end Whole_Class;
      function Next (T : in out Tank) return Natural is
      begin
         T.Size := T.Size + 1;
         return T.Size;
      end Next;
      procedure By_Access (T : access Tank) is
      begin
         T.Size := T.Size + 1;
      end By_Access;
   end Tanks;

   --  Properties that are inherited functions, or class-wide ones

   package Bases is
      type Base is tagged record
         A, B, C : Integer := 0;
      end record;
      function First (X : Base) return Integer is (X.A);
      function Second (X : Base'Class) return Integer is (X.B);
      type Plain is record
         A : Integer := 0;
      end record;
      function First (X : Plain) return Integer is (X.A);
   end Bases;

   package Derived is
      type Child is new Bases.Base with null record
        with Stable_Properties => (First, Bases.Second);
      procedure Change (X : in out Child; Which : Positive);
      type Other is new Bases.Plain
        with Stable_Properties => (First);
      procedure Change (X : in out Other);
   end Derived;

   package body Derived is
      procedure Change (X : in out Child; Which : Positive) is
      begin
         if Which = 1 then
            X.A := X.A + 1;
         elsif Which = 2 then
            X.B := X.B + 1;
         else
            X.C := X.C + 1;
         end if;
      end Change;
      procedure Change (X : in out Other) is
      begin
         X.A := X.A + 1;
      end Change;
   end Derived;

   --  A type in a generic package; a result that is an unconstrained array

   generic
      type Item is private;
   package Stacks is
      type Stack is private
        with Stable_Properties => (Name, Limit);
      function Name (S : Stack) return String;
      function Limit (S : Stack) return Item;
      procedure Set_Limit (S : in out Stack; To : Item)
        with Stable_Properties => (not Limit);
      procedure Rename (S : in out Stack);
      procedure Break (S : in out Stack; To : Item);
   private
      type Stack is record
         Its_Limit : Item;
         Length    : Natural := 1;
      end record;
   end Stacks;

   package body Stacks is
      function Name (S : Stack) return String is ([1 .. S.Length => 'x']);
      function Limit (S : Stack) return Item is (S.Its_Limit);
      procedure Set_Limit (S : in out Stack; To : Item) is
      begin
         S.Its_Limit := To;
      end Set_Limit;
      procedure Rename (S : in out Stack) is
      begin
         S.Length := S.Length + 1;
      end Rename;
      procedure Break (S : in out Stack; To : Item) is
      begin
         S.Its_Limit := To;
      end Break;
   end Stacks;

   package Integer_Stacks is new Stacks (Integer);

   T, U : aliased Tanks.Tank;
   H    : Tanks.Holder;
   C    : Derived.Child;
   O    : Derived.Other;
   S    : Integer_Stacks.Stack;
   N    : Natural;

   procedure Text is begin T.Text; end Text;
   procedure Two is begin T.Two; end Two;
   procedure Component is begin T.Component (H); end Component;
   procedure Parameter is begin T.Parameter (4); end Parameter;
   procedure Direct is begin T.Direct; end Direct;
   procedure Prefixed is begin T.Prefixed; end Prefixed;
   procedure Expanded is begin T.Expanded; end Expanded;
   procedure Two_0 is begin T.Two_Tanks (U, 3); end Two_0;
   procedure Two_1 is begin T.Two_Tanks (U, 1); end Two_1;
   procedure Two_2 is begin T.Two_Tanks (U, 2); end Two_2;
   procedure Whole is begin T.Whole_Class; end Whole;
   procedure Next is begin N := T.Next; end Next;
   procedure By_Access is begin Tanks.By_Access (T'Access); end By_Access;
   procedure Child_1 is begin C.Change (1); end Child_1;
   procedure Child_2 is begin C.Change (2); end Child_2;
   procedure Child_3 is begin C.Change (3); end Child_3;
   procedure Other is begin Derived.Change (O); end Other;
   procedure Set is begin Integer_Stacks.Set_Limit (S, 3); end Set;
   procedure Rename is begin Integer_Stacks.Rename (S); end Rename;
   procedure Break_1 is begin Integer_Stacks.Break (S, 3); end Break_1;
   procedure Break_2 is begin Integer_Stacks.Break (S, 4); end Break_2;

   procedure Try_1 is new Try (Text);
   procedure Try_2 is new Try (Two);
   procedure Try_3 is new Try (Component);
   procedure Try_4 is new Try (Parameter);
   procedure Try_5 is new Try (Direct);
   procedure Try_6 is new Try (Prefixed);
   procedure Try_7 is new Try (Expanded);
   procedure Try_8 is new Try (Two_0);
   procedure Try_9 is new Try (Two_1);
   procedure Try_10 is new Try (Two_2);
   procedure Try_11 is new Try (Whole);
   procedure Try_12 is new Try (Next);
   procedure Try_13 is new Try (By_Access);
   procedure Try_14 is new Try (Child_1);
   procedure Try_15 is new Try (Child_2);
   procedure Try_16 is new Try (Child_3);
   procedure Try_17 is new Try (Other);
   procedure Try_18 is new Try (Set);
   procedure Try_19 is new Try (Rename);
   procedure Try_20 is new Try (Break_1);
   procedure Try_21 is new Try (Break_2);
begin
   Put_Line ("Not mentioned in the postcondition");
   Try_1 ("another function, for strings");
   Try_2 ("another function, with two parameters");
   Try_3 ("a component");
   Try_4 ("a parameter");
   Put_Line ("Mentioned in the postcondition");
   Try_5 ("direct name");
   Try_6 ("prefixed name");
   Try_7 ("expanded name, not evaluated");
   Put_Line ("Parameters");
   Try_8 ("neither changed");
   Try_9 ("first parameter changed");
   Try_10 ("second parameter changed");
   Try_11 ("class-wide parameter");
   Try_12 ("function with mode in out");
   Try_13 ("access parameter");
   Put_Line ("Inherited functions");
   Try_14 ("inherited function");
   Try_15 ("class-wide function");
   Try_16 ("other component");
   Try_17 ("inherited function of an untagged type");
   Put_Line ("Generic package");
   Try_18 ("excluded property");
   Try_19 ("string");
   Try_20 ("same value");
   Try_21 ("other value");
end Specific;
