--  Comparisons of access-to-subprogram values (RM 4.5.2), and conditional
--  expressions with such values

with Ada.Containers.Vectors;
with Ada.Text_IO; use Ada.Text_IO;
procedure Comparisons is
   type Func is access function (X : Integer) return Integer;
   type New_Func is new Func;

   function Inc (X : Integer) return Integer is (X + 1);
   function Dec (X : Integer) return Integer is (X - 1);

   I : constant Func := Inc'Access;
   D : constant Func := Dec'Access;
   F : Func := I;
   G : Func;

   procedure Show (Name : String; Value : Boolean) is
   begin
      Put_Line (Name & ": " & Value'Image);
   end Show;

   type Rec (Has_Func : Boolean := True) is record
      case Has_Func is
         when True  => F : Func := I;
         when False => N : Integer;
      end case;
   end record;

   type Vec is array (Positive range <>) of Func;

   type Base is tagged record
      F : Func;
   end record;
   type Extended is new Base with record
      G : Func;
   end record;

   generic
      type T is private;
   package Pairs is
      type Pair is record
         A, B : T;
      end record;
      function Is_Same (P : Pair) return Boolean is (P.A = P.B);
   end Pairs;

   package Func_Pairs is new Pairs (Func);

   package Hidden is
      type Action is private;
      No_Action : constant Action;
      function Make (F : Func) return Action;
   private
      type Action is new Func;
      No_Action : constant Action := null;
      function Make (F : Func) return Action is (Action (F));
   end Hidden;

   package Func_Vectors is new Ada.Containers.Vectors (Positive, Func);

   package Own_Equality is
      type Callback is access procedure;
      function "=" (Left, Right : Callback) return Boolean;
   end Own_Equality;

   package body Own_Equality is
      function "=" (Left, Right : Callback) return Boolean is (True);
   end Own_Equality;

   function Pick (N : Integer) return Func is
     (case N is when 1 => Inc'Access, when 2 => D, when 3 => Dec'Access,
                when others => null);

   function Up (Yes : Boolean) return Func is
     (if Yes then Inc'Access else null);

   procedure Nested (Level : Integer; Outer : Func) is
      function Add (X : Integer) return Integer is (X + Level);
      type Local is access function (X : Integer) return Integer;
      Mine : constant Local := Add'Access;
      Copy : constant Local := Mine;
   begin
      Show ("Same frame", Mine = Copy);
      Show ("Other subprogram", Mine = Local (Outer));
   end Nested;

   procedure First is null;
   procedure Second is null;

   X, Y : Rec;
   V : constant Vec := (I, D, null);
   W : constant Vec (2 .. 4) := (I, D, null);
   N, M : New_Func := New_Func (I);
   E1, E2 : Extended := (I, D);
   C : Func_Vectors.Vector;
begin
   Show ("F = I", F = I);
   Show ("F = D", F = D);
   Show ("F /= D", F /= D);
   Show ("G = F", G = F);
   Show ("G = null", G = null);
   Show ("F in D | I", F in D | I);
   Show ("G in D | null", G in D | null);
   Show ("F not in D | null", F not in D | null);

   Show ("Records", X = Y);
   Y.F := D;
   Show ("Records", X = Y);
   Y := (False, 1);
   Show ("Records", X = Y);
   Show ("Arrays", V = W);
   Show ("Slices", V (1 .. 2) = W (3 .. 4));
   Show ("Extensions", E1 = E2);
   E2.G := I;
   Show ("Extensions", E1 = E2);
   Show ("View conversions", Base (E1) = Base (E2));
   Show ("Class-wide", Base'Class (E1) = Base'Class (E2));
   Show ("Derived type", N = M);
   M := New_Func (D);
   Show ("Derived type", N = M);

   Show ("Formal type", Func_Pairs.Is_Same ((F, I)));
   Show ("Formal type", Func_Pairs.Is_Same ((F, D)));
   declare
      use type Hidden.Action;
   begin
      Show ("Private type", Hidden.Make (I) = Hidden.Make (F));
      Show ("Private type", Hidden.Make (I) = Hidden.Make (D));
      Show ("Private type", Hidden.Make (I) = Hidden.No_Action);
   end;
   C.Append (I);
   C.Append (D);
   Show ("Container", C.Contains (D));
   Show ("Container", C.Contains (null));
   declare
      use Own_Equality;
      P : constant Own_Equality.Callback := First'Access;
   begin
      Show ("Own equality", P = Second'Access);
      Show ("Own equality", P /= Second'Access);
   end;
   Nested (1, I);
   Nested (2, I);

   Put_Line (Pick (1) (10)'Image & Pick (2) (10)'Image & Pick (3) (10)'Image);
   Show ("Pick (4)", Pick (4) = null);
   Put_Line (Up (True) (10)'Image);
   Show ("Up (False)", Up (False) = null);
   F := (if F = D then Inc'Access elsif F = I then Dec'Access else null);
   Put_Line (F (10)'Image);
end Comparisons;
