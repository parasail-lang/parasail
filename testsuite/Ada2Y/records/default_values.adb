--  "<>" in aggregates of types with discriminants, RM 4.3.1 (19.1)
with Ada.Text_IO; use Ada.Text_IO;
procedure Default_Values is
   Count : Integer := 0;
   function Next return Integer is
   begin
      Count := Count + 1;
      return Count;
   end Next;
   type Ints is array (Positive range <>) of Integer;
   subtype Small is Integer range 0 .. 20;
   type Rec (Low : Small := 1; High : Small := 0) is record
      Length : Integer := High - Low + 1;
      Items  : Ints (Low .. High) := (others => 7);
      Plain  : Ints (Low .. High);
      Number : Integer := Next;
   end record;

   package P is
      type Vec (Size : Natural) is record
         Total : Integer;
         Items : Ints (1 .. Size);
      end record;
      function Make (Size : Natural) return Vec;
   private
      Start : constant Integer := 3;
      type Hidden (Size : Natural) is record
         First : Integer := Start * Size;
         Last  : Integer := Start + Size;
      end record;
      function Make (Size : Natural) return Vec is
        (Size, Total => Hidden'(Size, others => <>).First, Items => <>);
   end P;

   package Q is
      type Open (Size : Natural) is private;
      function Sum (X : Open) return Integer;
   private
      Start : constant Integer := 3;
      type Open (Size : Natural) is record
         First : Integer := Start * Size;
      end record;
      function Sum (X : Open) return Integer is (X.First);
   end Q;
   type Outer (Size : Natural) is record
      Inner : Q.Open (Size);
      Flag  : Boolean := Size > 2;
   end record;

   type Shape (Round : Boolean) is record
      Name : Character := 'S';
      case Round is
         when True  => Radius : Integer := 5;
         when False => Side : Integer := 6;
      end case;
   end record;

   N : constant Positive := 2;
   R : Rec := (N, N + 2, Items | Plain => <>, Length => <>, Number => 0);
   O : constant Outer := (Size => 4, others => <>);
   A : constant Shape := (True, Name => 'A', Radius => <>);
   B : constant Shape := (False, others => <>);
begin
   Put_Line (R.Length'Image & R.Items'First'Image & R.Items'Last'Image
             & R.Items (4)'Image & R.Plain'First'Image & R.Plain'Last'Image
             & Count'Image);
   R := (Low => 5, High => 6, others => <>);
   Put_Line (R.Length'Image & R.Items'First'Image & R.Items (6)'Image
             & R.Number'Image & Count'Image);
   Put_Line (P.Make (4).Total'Image & P.Make (4).Items'Last'Image);
   Put_Line (Q.Sum (O.Inner)'Image & O.Flag'Image);
   Put_Line (A.Name & A.Radius'Image & B.Name & B.Side'Image);
end Default_Values;
