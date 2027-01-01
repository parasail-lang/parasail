--  Profiles and conventions of subprograms and access types, RM 3.10.2 (32/5)
--  and 4.6 (24.24/6).  The places marked as errors are illegal.
procedure Conformance is
   type Func is access function (X : Integer) return Integer;
   type Proc is access procedure (X : Integer);
   type Prot is access protected procedure (X : Integer);
   type Binary is access function (X, Y : Integer) return Integer;
   type Color is (Red, Green);
   type Color_Func is access function return Color;

   function Inc (X : Integer) return Integer is (X + 1);
   function Narrow (X : Positive) return Integer is (X);
   function Narrow_Result (X : Integer) return Natural is (abs X);
   function Plus (X, Y : Integer) return Integer renames "+";
   function First return Color renames Red;
   procedure Put (X : Integer) is null;
   procedure Change (X : in out Integer) is null;

   protected Obj is
      procedure Set (X : Integer);
      procedure Set_Positive (X : Positive);
   end Obj;
   F : Func := Narrow'Access;                                       -- ERROR:
   P : Proc := Put'Access;                                          -- OK.
   Q : Prot := Obj.Set'Access;                                      -- OK.
   L : access function (X : Integer) return Integer := Inc'Access;  -- OK.
   N : access function (X : Positive) return Integer;
   B : Binary;
   C : Color_Func;

   type Rec is record
      Op : Func;
   end record;
   R : Rec := (Op => Narrow'Access);                                -- ERROR:
   A : array (1 .. 2) of Func := (Inc'Access, Narrow'Access);       -- ERROR:

   procedure Run (G : access function (X : Integer) return Integer) is null;
   function Pick (G : Func) return Func is (G);

   protected body Obj is
      procedure Local (X : Integer) is null;
      procedure Set (X : Integer) is
      begin
         Q := Set_Positive'Access;                                  -- ERROR:
         Q := Set'Access;                                           -- OK.
         Q := Local'Access;                                         -- ERROR:
         P := Set'Access;                                           -- ERROR:
      end Set;
      procedure Set_Positive (X : Positive) is null;
   end Obj;

   generic
      with procedure Formal (X : Integer);
   package Gen is
      procedure Own (X : Integer) is null;
      G : Proc := Own'Access;                                       -- OK.
   end Gen;
   package body Gen is
      type Inner is access procedure (X : Integer);
      I : Inner;
   begin
      I := Own'Access;                                              -- OK.
      P := Put'Access;                                              -- OK.
      P := Own'Access;                                              -- ERROR:
      P := Formal'Access;                                           -- ERROR:
   end Gen;
begin
   F := Narrow_Result'Access;                                       -- ERROR:
   P := Change'Access;                                              -- ERROR:
   P := Obj.Set'Access;                                             -- ERROR:
   Q := Obj.Set_Positive'Access;                                    -- ERROR:
   Q := Put'Access;                                                 -- ERROR:
   Q := Prot (P);                                                   -- ERROR:
   B := Plus'Access;                                                -- ERROR:
   C := First'Access;                                               -- ERROR:
   C := Green'Access;                                               -- ERROR:
   F := (if F = null then Narrow'Access else Inc'Access);           -- ERROR:
   F := Pick (Narrow'Access);                                       -- ERROR:
   if F = Narrow'Access then                                        -- ERROR:
      null;
   end if;
   Run (Inc'Access);                                                -- OK.
   Run (F);                                                         -- OK.
   Run (Narrow'Access);                                             -- ERROR:
   N := L;                                                          -- ERROR:
   N := F;                                                          -- ERROR:
   L := F;                                                          -- OK.
end Conformance;
