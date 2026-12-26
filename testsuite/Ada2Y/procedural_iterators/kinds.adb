--  Kinds of iterating procedure, and what they needed
with Ada.Text_IO; use Ada.Text_IO;
procedure Kinds is

   --  Null procedures that a type inherits from an interface

   package Sources is
      type Source is interface;
      procedure Visit
        (S : Source; Process : not null access procedure (N : Integer))
        is null;
      procedure Describe (S : Source) is null;

      type Root is tagged null record;
      type Silent is new Root and Source with null record;
      type Loud is new Root and Source with null record;
      overriding procedure Visit
        (S : Loud; Process : not null access procedure (N : Integer));
      overriding procedure Describe (S : Loud);
   end Sources;

   package body Sources is
      procedure Visit
        (S : Loud; Process : not null access procedure (N : Integer)) is
      begin
         Process (1);
         Process (2);
      end Visit;

      procedure Describe (S : Loud) is
      begin
         Put_Line ("loud");
      end Describe;
   end Sources;

   procedure Show (S : Sources.Source'Class) is
   begin
      S.Describe;
      for (N) of S.Visit loop
         Put_Line ("item" & Integer'Image (N));
      end loop;
   end Show;

   --  A protected procedure and an entry, also when they are renamed

   subtype Small is Integer range 1 .. 3;
   type Values is array (Small) of Integer;

   protected Store is
      procedure Set (Index : Small; Value : Integer);
      procedure Each
        (Process : not null access procedure (I : Small; V : Integer));
      entry Wait_For_All
        (Process : not null access procedure (I : Small; V : Integer));
   private
      Items : Values := (others => 0);
      Ready : Boolean := False;
   end Store;

   protected body Store is
      procedure Set (Index : Small; Value : Integer) is
      begin
         Items (Index) := Value;
         Ready := (for all V of Items => V /= 0);
      end Set;

      procedure Each
        (Process : not null access procedure (I : Small; V : Integer)) is
      begin
         for I in Items'Range loop
            Process (I, Items (I));
         end loop;
      end Each;

      entry Wait_For_All
        (Process : not null access procedure (I : Small; V : Integer))
        when Ready is
      begin
         for I in Items'Range loop
            Process (I, Items (I));
         end loop;
      end Wait_For_All;
   end Store;

   procedure Every_One
     (Process : not null access procedure (I : Small; V : Integer))
     renames Store.Wait_For_All;

   --  A procedure selected by an access value

   procedure Up (Process : access procedure (N : Integer)) is
   begin
      Process (1);
      Process (2);
   end Up;

   procedure Down (Process : access procedure (N : Integer)) is
   begin
      Process (2);
      Process (1);
   end Down;

   type Iterating is
     access procedure (Process : access procedure (N : Integer));

   Choice : Iterating := Up'Access;

   --  An instance of a generic procedure

   generic
      type Element is (<>);
   procedure Each_Value (Process : access procedure (E : Element));

   procedure Each_Value (Process : access procedure (E : Element)) is
   begin
      for E in Element loop
         Process (E);
      end loop;
   end Each_Value;

   type Color is (Red, Green, Blue);
   procedure Each_Color is new Each_Value (Color);

   Quiet : Sources.Silent;
   Noisy : Sources.Loud;
begin
   Show (Quiet);
   Quiet.Describe;
   Show (Noisy);

   for I in Small loop
      Store.Set (I, I * 10);
   end loop;
   for (I, V) of Store.Each loop
      Put_Line (Integer'Image (I) & Integer'Image (V));
   end loop;
   for (I, V) of Every_One loop
      Put_Line (Integer'Image (I) & Integer'Image (-V));
   end loop;

   for (N) of Choice.all loop
      Put (Integer'Image (N));
   end loop;
   Choice := Down'Access;
   for (N) of Choice.all loop
      Put (Integer'Image (N));
   end loop;
   New_Line;

   for (C) of Each_Color loop
      Put (Color'Image (C) & " ");
   end loop;
   New_Line;
end Kinds;
