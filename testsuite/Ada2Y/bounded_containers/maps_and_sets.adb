--  Bounded maps and sets
with Ada.Text_IO; use Ada.Text_IO;
with Ada.Containers.Bounded_Hashed_Maps;
with Ada.Containers.Bounded_Ordered_Maps;
with Ada.Containers.Bounded_Hashed_Sets;
with Ada.Containers.Bounded_Ordered_Sets;
procedure Maps_And_Sets is
   use Ada.Containers;

   function Hash (N : Integer) return Hash_Type is (Hash_Type (abs N mod 7));

   package H_Maps is new Bounded_Hashed_Maps
     (Integer, Integer, Hash, Equivalent_Keys => "=");
   package O_Maps is new Bounded_Ordered_Maps (Integer, Integer);

   type Rec is record
      Key, Value : Integer;
   end record;
   function Key_Of (R : Rec) return Integer is (R.Key);
   function Hash (R : Rec) return Hash_Type is (Hash (R.Key));
   function Same_Key (L, R : Rec) return Boolean is (L.Key = R.Key);
   function "<" (L, R : Rec) return Boolean is (L.Key < R.Key);

   package H_Sets is new Bounded_Hashed_Sets (Rec, Hash, Same_Key);
   package H_Keys is new H_Sets.Generic_Keys (Integer, Key_Of, Hash, "=");
   package O_Sets is new Bounded_Ordered_Sets (Rec);
   package O_Keys is new O_Sets.Generic_Keys (Integer, Key_Of);

   HM : H_Maps.Map (Capacity => 3, Modulus => 5);
   OM : O_Maps.Map (Capacity => 3);
   HS : H_Sets.Set (Capacity => 3, Modulus => 5);
   OS : O_Sets.Set (Capacity => 3);

   procedure Double (Item : in out Rec) is
   begin
      Item.Value := Item.Value * 2;
   end Double;
begin
   --  Capacity and equality
   for I in 1 .. 3 loop
      HM.Insert (I, I * I);
      OM.Insert (4 - I, I * I);
      HS.Insert ((I, I * 10));
      OS.Insert ((4 - I, I * 10));
   end loop;
   begin
      HM.Insert (4, 16);
      Put_Line ("no exception");
   exception
      when Capacity_Error => Put_Line ("Capacity_Error, hashed map");
   end;
   begin
      OM.Insert (4, 16);
      Put_Line ("no exception");
   exception
      when Capacity_Error => Put_Line ("Capacity_Error, ordered map");
   end;
   begin
      HS.Insert ((4, 16));
      Put_Line ("no exception");
   exception
      when Capacity_Error => Put_Line ("Capacity_Error, hashed set");
   end;
   begin
      OS.Insert ((4, 16));
      Put_Line ("no exception");
   exception
      when Capacity_Error => Put_Line ("Capacity_Error, ordered set");
   end;
   HM.Include (2, 22);   --  no new element
   HM.Replace (3, 33);
   Put_Line (HM.Length'Image & HM.Element (2)'Image & HM.Element (3)'Image);
   Put_Line (OM.First_Key'Image & OM.Last_Element'Image);

   --  Assignment depends on the capacity of the target
   declare
      use type H_Maps.Map;
      Other : H_Maps.Map := HM;
      Small : O_Maps.Map (2);
      Large : O_Maps.Map (9);
   begin
      Put_Line (Boolean'Image (Other = HM));
      Other.Delete (1);
      Other.Insert (8, 64);
      Put_Line (Boolean'Image (Other = HM) & HM.Contains (1)'Image);
      Large.Assign (OM);
      Put_Line (Large.Length'Image & Large.Capacity'Image);
      begin
         Small.Assign (OM);
         Put_Line ("no exception");
      exception
         when Capacity_Error => Put_Line ("Capacity_Error, Assign");
      end;
      Large.Move (OM);
      Put_Line (Large.Length'Image & OM.Length'Image);
      OM.Move (Large);
   end;

   declare
      C : H_Maps.Cursor := HM.Find (2);
   begin
      HM.Delete (C);
      Put_Line (H_Maps.Has_Element (C)'Image & HM.Length'Image);
   end;

   --  References and iteration
   for E of OM loop
      E := E + 1;
   end loop;
   OM (3) := 77;
   for C in OM.Iterate loop
      Put (O_Maps.Key (C)'Image & " =>" & Integer'Image (OM (C)) & ";");
   end loop;
   New_Line;

   --  The elements of sets, by key
   Put_Line (H_Keys.Element (HS, 2).Value'Image
     & H_Keys.Contains (HS, 5)'Image & O_Keys.Element (OS, 1).Value'Image);
   H_Keys.Update_Element_Preserving_Key
     (HS, H_Keys.Find (HS, 2), Double'Access);
   O_Keys.Update_Element_Preserving_Key
     (OS, O_Keys.Find (OS, 1), Double'Access);
   O_Keys.Reference_Preserving_Key (OS, 2).Value := 5;
   Put_Line (H_Keys.Element (HS, 2).Value'Image
     & O_Keys.Element (OS, 1).Value'Image
     & O_Keys.Element (OS, 2).Value'Image);
   O_Keys.Replace (OS, 3, (3, 99));
   Put_Line (OS.Last_Element.Value'Image
     & O_Sets.Element (O_Keys.Floor (OS, 2)).Key'Image);
   O_Keys.Exclude (OS, 3);
   H_Keys.Delete (HS, 1);
   Put_Line (OS.Length'Image & HS.Length'Image);

   --  A cursor denotes the same element after Replace_Element
   declare
      C : constant O_Sets.Cursor := OS.First;
      D : constant H_Sets.Cursor := H_Keys.Find (HS, 2);
   begin
      OS.Replace_Element (C, (50, 51));
      HS.Replace_Element (D, (60, 61));
      Put_Line (O_Sets.Element (C).Key'Image & O_Sets.Element (C).Value'Image
        & H_Sets.Element (D).Key'Image & H_Sets.Element (D).Value'Image);
      Put_Line (Boolean'Image (O_Sets."=" (OS.Last, C))
        & Boolean'Image (H_Sets."=" (H_Keys.Find (HS, 60), D)));
   end;

   --  Set operations
   declare
      use type O_Sets.Set;
      A, B : O_Sets.Set (5);
      procedure Show (S : O_Sets.Set) is
      begin
         for R of S loop
            Put (R.Key'Image);
         end loop;
         New_Line;
      end Show;
   begin
      for I in 1 .. 4 loop
         A.Insert ((I, 0));
         B.Include ((I * 2 mod 7, 0));
      end loop;
      Show (A or B);
      Show (A and B);
      Show (A - B);
      Show (A xor B);
      Put_Line (A.Overlap (B)'Image & A.Is_Subset (B)'Image
        & O_Sets.Is_Subset (A and B, A)'Image);
   end;
end Maps_And_Sets;
