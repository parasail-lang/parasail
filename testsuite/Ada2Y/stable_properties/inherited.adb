--  Subprograms that a derived type with stable properties inherits,
--  RM 7.3.4 (29.c/5)

with Ada.Assertions; use Ada.Assertions;
with Ada.Text_IO; use Ada.Text_IO;
procedure Inherited is

   package Boats is
      type Amount is range 0 .. 1_000;
      Usual : constant Amount := 3;

      type Boat is tagged record
         Crew, Load : Amount := 1;
      end record;
      function Crew_Of (B : Boat) return Amount is (B.Crew);
      function Load_Of (B : Boat) return Amount is (B.Load);

      --  Parameters that need names of this package, and defaults
      procedure Add_Load (B : in out Boat; By : Amount := Usual);
      procedure Hire (B : in out Boat; Number : Amount := Usual);
      function Launch (B : in out Boat; Number : Amount := 1) return String;
      procedure Join (A, B : in out Boat);
      procedure Reset (B : out Boat);
      procedure Hidden (B : in out Boat);
      procedure Replaced (B : in out Boat);

      --  Calls Hire, dispatching
      procedure Hire_Any (B : in out Boat'Class);
      function Kind (B : Boat) return String is ("Boat");
      procedure Show_Kind (B : in out Boat);
   end Boats;

   package body Boats is
      procedure Add_Load (B : in out Boat; By : Amount := Usual) is
      begin
         B.Load := B.Load + By;
      end Add_Load;
      procedure Hire (B : in out Boat; Number : Amount := Usual) is
      begin
         B.Crew := B.Crew + Number;
      end Hire;
      function Launch (B : in out Boat; Number : Amount := 1) return String is
      begin
         B.Crew := B.Crew + Number - 1;
         return "launched";
      end Launch;
      procedure Join (A, B : in out Boat) is
      begin
         A.Load := A.Load + B.Load;
         B.Crew := B.Crew + 1;
      end Join;
      procedure Reset (B : out Boat) is
      begin
         B.Crew := 9;
         B.Load := 9;
      end Reset;
      procedure Hidden (B : in out Boat) is
      begin
         B.Crew := B.Crew + 1;
      end Hidden;
      procedure Replaced (B : in out Boat) is
      begin
         B.Crew := B.Crew + 1;
      end Replaced;
      procedure Hire_Any (B : in out Boat'Class) is
      begin
         B.Hire (2);
      end Hire_Any;
      procedure Show_Kind (B : in out Boat) is
      begin
         --  This dispatches, so the tag has to be kept
         Put_Line ("  the kind is " & Kind (Boat'Class (B)));
      end Show_Kind;
   end Boats;

   --  Boat has no properties, but Ferry has one

   package Ferries is
      type Ferry is new Boats.Boat with private
        with Stable_Properties => (Crew_Of);
      function Kind (F : Ferry) return String is ("Ferry");
   private
      type Ferry is new Boats.Boat with record
         Cars : Natural := 0;
      end record;
      overriding procedure Hidden (F : in out Ferry) is null;
      overriding procedure Replaced (F : in out Ferry)
        with Stable_Properties => (not Crew_Of);
   end Ferries;

   package body Ferries is
      use type Boats.Amount;
      procedure Replaced (F : in out Ferry) is
      begin
         F.Crew := F.Crew + 5;
      end Replaced;
   end Ferries;

   --  Fast_Ferry has no property of its own, but inherits the subprograms
   --  of Ferry with their postconditions

   package Fast is
      type Fast_Ferry is new Ferries.Ferry with null record;
   end Fast;

   --  An untagged type, with an operator and a function that returns it

   package Units is
      type Length is record
         Value : Integer := 0;
         Scale : Integer := 1;
      end record;
      function "+" (L, R : Length) return Length is
        ((L.Value + R.Value, L.Scale));
      function Scaled (L : in out Length) return Length;
      procedure Set (L : in out Length; Scale : Integer);
      function Scale_Of (L : Length) return Integer is (L.Scale);
   end Units;

   package body Units is
      function Scaled (L : in out Length) return Length is
      begin
         L.Scale := L.Scale * 2;
         return L;
      end Scaled;
      procedure Set (L : in out Length; Scale : Integer) is
      begin
         L.Scale := Scale;
      end Set;
   end Units;

   package Fixed_Units is
      type Fixed is new Units.Length
        with Stable_Properties => (Scale_Of);
   end Fixed_Units;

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

   B  : Boats.Boat;
   F, F2 : Ferries.Ferry;
   FF : Fast.Fast_Ferry;
   L  : Fixed_Units.Fixed;
   use type Fixed_Units.Fixed;

   procedure Boat_Hire is begin B.Hire; end Boat_Hire;
   procedure Load is begin F.Add_Load; end Load;
   procedure Hire is begin F.Hire; end Hire;
   procedure Hire_0 is begin F.Hire (Number => 0); end Hire_0;
   procedure Launch is begin Put_Line ("  " & F.Launch); end Launch;
   procedure Launch_2 is begin
      Put_Line ("  " & F.Launch (Number => 2)); end Launch_2;
   procedure Join is begin F.Join (F2); end Join;
   procedure Reset is begin F.Reset; end Reset;
   procedure Hidden is begin F.Hidden; end Hidden;
   procedure Replaced is begin F.Replaced; end Replaced;
   procedure Any_1 is begin B.Hire_Any; end Any_1;
   procedure Any_2 is begin F.Hire_Any; end Any_2;
   procedure Any_3 is begin FF.Hire_Any; end Any_3;
   procedure Kind is begin F.Show_Kind; end Kind;
   procedure Fast_Hire is begin FF.Hire; end Fast_Hire;
   procedure Fast_Load is begin FF.Add_Load (7); end Fast_Load;
   procedure Set_1 is begin Fixed_Units.Set (L, 1); end Set_1;
   procedure Set_2 is begin Fixed_Units.Set (L, 2); end Set_2;
   procedure Plus is begin L := L + (3, 1); end Plus;
   procedure Scaled is begin L := Fixed_Units.Scaled (L); end Scaled;

   procedure Try_1 is new Try (Boat_Hire);
   procedure Try_2 is new Try (Load);
   procedure Try_3 is new Try (Hire);
   procedure Try_4 is new Try (Hire_0);
   procedure Try_5 is new Try (Launch);
   procedure Try_6 is new Try (Launch_2);
   procedure Try_7 is new Try (Join);
   procedure Try_8 is new Try (Reset);
   procedure Try_9 is new Try (Hidden);
   procedure Try_10 is new Try (Replaced);
   procedure Try_11 is new Try (Any_1);
   procedure Try_12 is new Try (Any_2);
   procedure Try_13 is new Try (Any_3);
   procedure Try_14 is new Try (Kind);
   procedure Try_15 is new Try (Fast_Hire);
   procedure Try_16 is new Try (Fast_Load);
   procedure Try_17 is new Try (Set_1);
   procedure Try_18 is new Try (Set_2);
   procedure Try_19 is new Try (Plus);
   procedure Try_20 is new Try (Scaled);

   type Action is access procedure
     (F : in out Ferries.Ferry; Number : Boats.Amount);
   Its_Hire : constant Action := Ferries.Hire'Access;
begin
   Try_1 ("the parent type");
   Try_2 ("changes something else");
   Try_3 ("changes the property");
   Try_4 ("does not change it");
   Try_5 ("function with mode in out");
   Try_6 ("the same with a change");
   Try_7 ("second parameter");
   Try_8 ("mode out");
   Try_9 ("overridden in the private part");
   Try_10 ("overridden with an aspect");
   Try_11 ("dispatching, parent type");
   Try_12 ("dispatching");
   Try_13 ("dispatching, inherited again");
   Try_14 ("dispatching in the inherited subprogram");
   Try_15 ("inherited again");
   Try_16 ("inherited again, changes something else");
   Try_17 ("untagged, same value");
   Try_18 ("untagged, other value");
   Try_19 ("operator");
   Try_20 ("function that returns the type");
   begin
      Its_Hire (F, 1);
      Put_Line ("'Access: no check has failed");
   exception
      when Assertion_Error => Put_Line ("'Access: Assertion_Error");
   end;
end Inherited;
