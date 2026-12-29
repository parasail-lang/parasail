--  Containers with the attributes Old and Result
with Ada.Text_IO; use Ada.Text_IO;
with Ada.Containers.Vectors;
with Ada.Containers.Ordered_Sets;
procedure Postconditions is
   package V is new Ada.Containers.Vectors (Positive, Integer);
   package S is new Ada.Containers.Ordered_Sets (Integer);
   use type V.Vector;
   use type Ada.Containers.Count_Type;
   type Rec is record Items : V.Vector; N : Integer; end record;
   function Doubled (X : V.Vector) return V.Vector with
     Post => (for all E of Doubled'Result => E mod 2 = 0)
       and then (for all C in X.Iterate => Doubled'Result (V.To_Index (C)) = 2 * X (C))
       and then (for all C in Doubled'Result.Iterate => V.Element (C) > 0);
   function Doubled (X : V.Vector) return V.Vector is
     ([for E of X => 2 * E]);
   procedure Add (R : in out Rec; I : Integer) with
     Post => (for all E of R.Items'Old => R.Items.Contains (E))
       and then (for some E of R.Items => E = I)
       and then (for all C in R.Items'Old.Iterate => R.Items (V.To_Index (C)) > 0);
   procedure Add (R : in out Rec; I : Integer) is
   begin
      if I = 13 then R.Items.Delete_First; end if;
      R.Items.Append (I); R.N := R.N + 1;
   end Add;
   function To_Set (X : V.Vector) return S.Set with
     Post => (for all E of X => (for some F of To_Set'Result => E = F));
   function To_Set (X : V.Vector) return S.Set is
      R : S.Set;
   begin
      for E of X loop R.Include (E); end loop;
      return R;
   end To_Set;
   procedure Put (X : V.Vector) is
   begin
      for E of X loop
         Put (E'Image);
      end loop;
      New_Line;
   end Put;
   A : Rec := ([1, 2, 3], 3);
   B : V.Vector := [1, 2, 3];

   --  X'Old within the predicate and within a nested expression
   procedure Grow (X : in out V.Vector) with
     Post => (for all E of X when E = 1 =>
                X.Length = X'Old.Length + 1
                  and then (for all F of X'Old => X.Contains (F)));
   procedure Grow (X : in out V.Vector) is
   begin
      X.Append (4);
   end Grow;
begin
   Grow (B);
   Put (B);
   Put (Doubled ([4, 5]));
   Add (A, 7);
   Put (A.Items);
   Put_Line (To_Set (A.Items & A.Items).Length'Image);
   begin
      Add (A, 13);
      Put_Line ("no exception");
   exception
      when others => Put_Line ("postcondition failed");
   end;
end Postconditions;
