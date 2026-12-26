--  Each generic unit here is only checked, by analyzing it once with types
--  that take the place of the formal types.  There must be no error.
--  The last ones are instantiated too.
with Ada.Text_IO;    use Ada.Text_IO;
with Ada.Finalization;

procedure Formal_Kinds is

   package Base is
      type Shape is abstract tagged record
         Id : Integer := 0;
      end record;
      function Area (S : Shape) return Float is abstract;
      procedure Rename (S : in out Shape; Id : Integer);

      type Printable is interface;
      function Image (P : Printable) return String is abstract;
   end Base;
   use Base;

   package body Base is
      procedure Rename (S : in out Shape; Id : Integer) is
      begin
         S.Id := Id;
      end Rename;
   end Base;

   type Index is range 1 .. 3;

   generic
      type Item is private;
      type Item_Access is access Item;
      type Table is array (Positive range <>) of Item;
      type Row is array (Index) of Item;
      with procedure Visit (X : in out Item);
   package Arrays_And_Access is
      procedure Visit_All (T : in out Table);
      function First (T : Table) return Item is (T (T'First));
      function Copy (P : Item_Access) return Item_Access;
      function Same (A, B : Row) return Boolean is (A = B);
   end Arrays_And_Access;

   package body Arrays_And_Access is
      procedure Visit_All (T : in out Table) is
      begin
         for I in T'Range loop
            Visit (T (I));
         end loop;
         for X of T loop
            Visit (X);
         end loop;
      end Visit_All;

      function Copy (P : Item_Access) return Item_Access is
      begin
         if P = null then
            return null;
         end if;
         return new Item'(P.all);
      end Copy;
   end Arrays_And_Access;

   generic
      type Fix is delta <>;
      type Flt is digits <>;
      type Bits is mod <>;
      type Int is range <>;
      type Enum is (<>);
   package Numbers is
      function To_Float (F : Fix) return Flt is (Flt (F) * 2.0);
      function Low (B : Bits) return Bits is ((B and 15) xor 1);
      function Digit (I : Int) return Int is (I mod 10 + Int'First - Int'First);
      function Next (E : Enum) return Enum is
        (if E = Enum'Last then Enum'First else Enum'Succ (E));
      Count : constant Integer := Enum'Pos (Enum'Last) + 1;
   end Numbers;

   generic
      type Any_Shape is new Shape with private;
      type Any_Tagged is tagged private;
      type Lim is limited private;
      type Known (Size : Natural) is private;
      type Unknown (<>) is private;
      type Printer is new Printable with private;
      with function Make (Id : Integer) return Any_Shape;
      with function Name (U : Unknown) return String is <>;
   package Tagged_Types is
      type Colored is new Any_Tagged with record
         Color : Integer := 1;
      end record;
      type Holder is limited record
         L : Lim;
         K : Known (3);
      end record;
      function Total (S : Any_Shape; P : Printer) return String;
      function Size_Of (K : Known) return Natural is (K.Size);
      function Name_Of (U : Unknown) return String is (Name (U) & "!");
   end Tagged_Types;

   package body Tagged_Types is
      function Total (S : Any_Shape; P : Printer) return String is
         Other : Any_Shape := Make (S.Id + 1);
      begin
         Rename (Other, 7);
         Other.Id := Other.Id + 1;
         return P.Image & Float'Image (Area (Other))
           & Float'Image (Area (Shape'Class (S)));
      end Total;
   end Tagged_Types;

   generic
      type Key is private;
      with function "<" (L, R : Key) return Boolean is <>;
      Limit : Positive := 10;
      Total : in out Integer;
   package Sorted is
      type List is private;
      Empty : constant List;
      procedure Add (L : in out List; K : Key);
      function Length (L : List) return Natural;
      Full : exception;
   private
      type Keys is array (1 .. Limit) of Key;
      type List is new Ada.Finalization.Controlled with record
         Count : Natural := 0;
         Data  : Keys;
      end record;
      Empty : constant List :=
        (Ada.Finalization.Controlled with Count => 0, Data => <>);
   end Sorted;

   package body Sorted is
      procedure Add (L : in out List; K : Key) is
         I : Natural := L.Count;
      begin
         if I = Limit then
            raise Full with "no room";
         end if;
         while I > 0 and then K < L.Data (I) loop
            L.Data (I + 1) := L.Data (I);
            I := I - 1;
         end loop;
         L.Data (I + 1) := K;
         L.Count := L.Count + 1;
         Total := Total + 1;
      end Add;

      function Length (L : List) return Natural is (L.Count);
   end Sorted;

   --  A formal package, with an instance and a generic unit inside
   generic
      with package S is new Sorted (<>);
      with procedure Show (N : Integer);
   package Uses_Sorted is
      procedure Fill (L : in out S.List; K : S.Key);
      generic
         type Extra is private;
      procedure Inner (E : Extra; L : S.List);
   end Uses_Sorted;

   package body Uses_Sorted is
      procedure Fill (L : in out S.List; K : S.Key) is
      begin
         for I in 1 .. S.Limit loop
            S.Add (L, K);
         end loop;
      exception
         when others =>
            Show (-1);
      end Fill;

      procedure Inner (E : Extra; L : S.List) is
         Copy : constant Extra := E;
      begin
         if Copy = E then
            Show (S.Length (L));
         end if;
      end Inner;

      procedure Inner_Of_Float is new Inner (Float);
      pragma Unreferenced (Inner_Of_Float);
   end Uses_Sorted;

   --  A recursive generic subprogram
   generic
      type Enum is (<>);
   procedure Show_Down (E : Enum);
   procedure Show_Down (E : Enum) is
   begin
      Put (" " & Enum'Image (E));
      if E > Enum'First then
         Show_Down (Enum'Pred (E));
      end if;
   end Show_Down;

   Sum : Integer := 0;
   package Int_List is new Sorted (Integer, Limit => 4, Total => Sum);

   procedure Show (N : Integer) is
   begin
      Put (Integer'Image (N));
   end Show;
   package Use_It is new Uses_Sorted (Int_List, Show);
   procedure Count is new Use_It.Inner (Character);
   procedure Down is new Show_Down (Boolean);

   L : Int_List.List;
begin
   Int_List.Add (L, 3);
   Use_It.Fill (L, 1);
   Count ('x', L);
   Show (Sum);
   Down (True);
   New_Line;
end Formal_Kinds;
