--  Assignment, predefined equality and copies for all kinds of limited types
--  (RM 7.5)
procedure Kinds is
   protected type Lock is
   private
      Count : Integer := 0;
   end Lock;
   protected body Lock is
   end Lock;

   type Locks is array (1 .. 2) of Lock;
   type Rec is record
      Part : Lock;
   end record;
   type Nested is record
      Part : Rec;
   end record;
   type Derived is new Rec;
   type Lim is limited record
      Value : Integer;
   end record;
   type Lim_2 is new Lim;
   type Shape is limited interface;
   type Root is tagged limited record
      Value : Integer := 1;
   end record;
   type Child is new Root with null record;

   procedure Copy (X : in out Root'Class; Y : Root'Class) is
   begin
      X := Y;   --  ERROR:
   end Copy;
   procedure Copy (X : in out Shape'Class; Y : Shape'Class) is
   begin
      X := Y;   --  ERROR:
   end Copy;

   generic
      type Item is limited private;
   procedure Set (X : in out Item; Y : Item);
   procedure Set (X : in out Item; Y : Item) is
   begin
      X := Y;   --  ERROR:
   end Set;

   A1, A2 : Locks;
   R1, R2 : Rec;
   N1, N2 : Nested;
   D1, D2 : Derived;
   L1, L2 : Lim;
   M1, M2 : Lim_2;
   C1, C2 : Child;

   function Old return Lim is
   begin
      return L1;   --  ERROR:
   end Old;
   function Old_2 return Lim is (L1);   --  ERROR:
   L3 : Lim := L1;   --  ERROR:
   C3 : Child := C1;   --  ERROR:
begin
   A1 := A2;   --  ERROR:
   A1 (1) := A2 (2);   --  ERROR:
   R1 := R2;   --  ERROR:
   N1 := N2;   --  ERROR:
   D1 := D2;   --  ERROR:
   L1 := L2;   --  ERROR:
   L1 := (Value => 1);   --  ERROR:
   M1 := M2;   --  ERROR:
   C1 := C2;   --  ERROR:
   if A1 = A2 then   --  ERROR:
      null;
   elsif R1 = R2 then   --  ERROR:
      null;
   elsif L1 = L2 then   --  ERROR:
      null;
   elsif C1 = C2 then   --  ERROR:
      null;
   end if;
end Kinds;
