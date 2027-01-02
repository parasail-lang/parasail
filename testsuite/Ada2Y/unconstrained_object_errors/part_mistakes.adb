--  Renaming, and the attribute Access, of parts that an assignment could make
--  vanish (RM 8.5.1 (5/5), 3.10.2 (26/3))
procedure Part_Mistakes is
   type Shape is tagged record
      Id : aliased Integer := 0;
   end record;
   type Circle is new Shape with record
      Radius : aliased Integer := 0;
   end record;

   type Flags is array (Positive range <>) of aliased Boolean;
   type Rec is record
      Name  : aliased String := "abc" with Constrained => True;
      Other : String := "abc";
      Short : aliased String (1 .. 3) := "abc";
      Set   : Flags := (True, False);
      S     : Shape'Class := Shape'(Id => 1);
   end record;
   type Lim is limited record
      Name : aliased String := "abc" with Constrained => True;
   end record;
   type List is array (1 .. 3) of String;

   type Bool_Ptr is access all Boolean;
   type Int_Ptr is access all Integer;
   type Str_Ptr is access all String;
   type Rec_Ptr is access Rec;

   X : Rec;
   L : Lim;
   Y : constant Rec := (others => <>);
   Z : List;
   P : Rec_Ptr;
   F : Flags;
   G : Flags := (1 .. 3 => True);
   V : Shape'Class := Circle'(1, 2) with Constrained => False;
   W : Shape'Class := Circle'(1, 2);

   R01 : Character renames X.Name (3);                  --  ERROR:
   R02 : Character renames X.Other (3);                 --  ERROR:
   R03 : Character renames X.Short (3);
   R04 : Character renames L.Name (3);
   R05 : Character renames Y.Name (3);
   R06 : Character renames Y.Other (3);
   R07 : Character renames P.Other (3);                 --  ERROR:
   R08 : Character renames P.all.Short (3);
   R09 : Character renames Z (1) (2);                   --  ERROR:
   R10 : String renames Z (1);
   R11 : String renames Z (1) (2 .. 3);                 --  ERROR:
   R12 : Boolean renames F (1);                         --  ERROR:
   R13 : Boolean renames G (1);
   R14 : Integer renames Circle (V).Radius;             --  ERROR:
   R15 : Integer renames Circle (V).Id;
   R16 : Integer renames V.Id;
   R17 : Integer renames Circle (W).Radius;
   R18 : Integer renames Circle (X.S).Radius;           --  ERROR:
   R19 : String renames X.Name;
   R20 : Character renames R19 (1);                     --  ERROR:

   A01 : Bool_Ptr := F (3)'Unchecked_Access;            --  ERROR:
   A02 : Bool_Ptr := G (3)'Unchecked_Access;
   A03 : Bool_Ptr := X.Set (1)'Unchecked_Access;        --  ERROR:
   A04 : Int_Ptr := Circle (V).Radius'Unchecked_Access; --  ERROR:
   A05 : Int_Ptr := Circle (V).Id'Unchecked_Access;
   A06 : Str_Ptr := X.Name'Unchecked_Access;            --  ERROR:
   A07 : Str_Ptr := L.Name'Unchecked_Access;

   --  Nothing changes for formal parameters that say nothing

   procedure Old (S : in out String; C : in out Shape'Class) is
      First : Character renames S (S'First);
      Radius : Integer renames Circle (C).Radius;
   begin
      First := 'x';
      Radius := 1;
   end Old;

   procedure Flexible
     (S : in out String with Constrained => False;
      C : in out Shape'Class with Constrained => False)
   is
      First : Character renames S (S'First);            --  ERROR:
      Radius : Integer renames Circle (C).Radius;       --  ERROR:
   begin
      null;
   end Flexible;
begin
   null;
end Part_Mistakes;
