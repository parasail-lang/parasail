--  Calls with prefixes, named parameters, allocators and null for subprograms
--  with controlling access parameters
with Ada.Text_IO; use Ada.Text_IO;
procedure Prefixed_And_Named is
   package P is
      type R is tagged limited private;
      procedure Set (X : not null access R; To : Integer);
      function Get (X : access constant R) return Integer;
      procedure Add (Left : access R; Right : access constant R);
      procedure Add (Left : access R; Right : Integer);
      procedure Reset (X : access R);
      procedure Old (X : in out R; K : Integer);
      function Twin (X : access R) return Integer;
   private
      type R is tagged limited record N : Integer := 1; end record;
   end P;
   package body P is
      procedure Set (X : not null access R; To : Integer) is begin X.N := To; end Set;
      function Get (X : access constant R) return Integer is begin return X.N; end Get;
      procedure Add (Left : access R; Right : access constant R) is begin Left.N := Left.N + Right.N; end Add;
      procedure Add (Left : access R; Right : Integer) is begin Left.Set (Left.Get + Right); end Add;
      procedure Reset (X : access R) is begin X.Set (0); end Reset;
      procedure Old (X : in out R; K : Integer) is begin X.N := X.N * K; end Old;
      function Twin (X : access R) return Integer is begin return 2 * Get (R'Class (X.all)'Access); end Twin;
   end P;
   package Q is
      type D is new P.R with private;
      overriding function Get (X : access constant D) return Integer;
      overriding procedure Reset (X : access D);
      procedure Only_D (X : access D; S : String := "default");
   private
      type D is new P.R with record Calls : aliased Integer := 0; end record;
   end Q;
   package body Q is
      function Get (X : access constant D) return Integer is begin return 1000 + P.R (X.all)'Access.Get; end Get;
      procedure Reset (X : access D) is begin P.Reset (P.R (X.all)'Access); X.Calls := X.Calls + 1; Put_Line ("reset" & X.Calls'Image); end Reset;
      procedure Only_D (X : access D; S : String := "default") is begin Put_Line (S & X.Calls'Image); end Only_D;
   end Q;
   generic
      type T is new P.R with private;
   procedure Use_It (X : access T);
   procedure Use_It (X : access T) is begin X.Add (5); T'Class (X.all).Reset; Put_Line ("generic" & X.Get'Image); end Use_It;
   procedure Use_D is new Use_It (Q.D);
   type Cls is access all P.R'Class;
   V : aliased P.R; W : aliased Q.D;
   C : Cls;
   A : access P.R'Class;
begin
   P.Set (V'Access, 3); V.Set (4); Q.Set (To => 7, X => W'Access); W.Set (8);
   Put_Line (V.Get'Image & P.Get (V'Access)'Image & Q.Get (W'Access)'Image & W.Get'Image);
   C := V'Access; C.Add (1); P.Add (C, 1); Put_Line (P.Get (C)'Image & C.Get'Image & C.all.Get'Image);
   C := W'Access; C.Add (1); P.Add (Left => C, Right => 1); Put_Line (P.Get (C)'Image & C.Get'Image & P.Get (X => C)'Image);
   C.Reset; P.Reset (C); W.Reset; Q.Reset (W'Access); V.Reset;
   Q.Add (W'Access, W'Access); C.Old (3); P.Old (C.all, 2);
   Put_Line (C.Twin'Image & P.Twin (V'Access)'Image);
   Q.Only_D (W'Access); W.Only_D ("prefix"); Q.Only_D (new Q.D); 
   P.Set (P.R'Class (W)'Access, 21); Put_Line (P.Get (P.R'Class (W)'Access)'Image);
   Use_D (W'Access);
   A := new Q.D; P.Set (A, 5); P.Add (A, 6); Put_Line (A.Get'Image);
   begin C := null; P.Set (C, 1); Put_Line ("no exception"); exception when Constraint_Error => Put_Line ("null 1"); end;
   begin A := null; Put_Line (P.Get (A)'Image); exception when Constraint_Error => Put_Line ("null 2"); end;
end Prefixed_And_Named;
