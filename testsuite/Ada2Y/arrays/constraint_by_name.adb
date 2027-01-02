--  Index constraints that consist of the names of subtypes, RM 3.6.1
with Ada.Text_IO; use Ada.Text_IO;
procedure Constraint_By_Name is
   subtype Place is Integer range 2 .. 4;
   type Flags is array (Boolean range <>) of Integer;
   type Grid is array (Positive range <>, Boolean range <>) of Integer;
   subtype Both is Flags (Boolean);
   type Ref is access Flags;
   type Two is array (1 .. 2) of Flags (Boolean);
   type Rec is record
      F : Flags (Boolean) := (1, 2);
   end record;

   S : String (Place) := "abc";
   G : Grid (1 .. 2, Boolean) := (others => (others => 3));
   B : Both := (4, 5);
   P : Ref := new Flags (Boolean);
   T : Two := (others => (others => 6));
   R : Rec;
   One : constant Flags := (True => 9);

   generic
      with procedure Assign;
   procedure Try (Name : String);

   procedure Try (Name : String) is
   begin
      Assign;
      Put_Line (Name & ": wrong, no exception");
   exception
      when Constraint_Error => Put_Line (Name & " is constrained");
   end Try;

   procedure Set_S is begin S := S & "d"; end Set_S;
   procedure Set_B is begin B := One; end Set_B;
   procedure Set_P is begin P.all := One; end Set_P;
   procedure Set_T is begin T (2) := One; end Set_T;
   procedure Set_R is begin R.F := One; end Set_R;
   procedure Try_S is new Try (Set_S);
   procedure Try_B is new Try (Set_B);
   procedure Try_P is new Try (Set_P);
   procedure Try_T is new Try (Set_T);
   procedure Try_R is new Try (Set_R);
begin
   P.all := (7, 8);
   Put_Line (S'First'Image & S'Last'Image & G'Length (2)'Image
             & B (True)'Image & P (True)'Image & T (2) (False)'Image);
   Try_S ("S");
   Try_B ("B");
   Try_P ("P.all");
   Try_T ("T (2)");
   Try_R ("R.F");
end Constraint_By_Name;
