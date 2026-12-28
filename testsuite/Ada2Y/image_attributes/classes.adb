--  Images of class-wide types, extensions, tasks and protected objects

with Ada.Text_IO; use Ada.Text_IO;
with Ada.Streams;   --  adds hidden operations to the types
with Ada.Strings.Text_Buffers.Unbounded; use Ada.Strings.Text_Buffers;
procedure Classes is

   package Shapes is
      type Shape is abstract tagged record
         Id : Integer := 1;
      end record;
      type Circle is new Shape with record
         Radius : Integer := 2;
      end record;
      type Dot is new Circle with null record;

      type Label is tagged record
         Size : Integer := 3;
      end record with Put_Image => Put_Label;
      procedure Put_Label
        (Buffer : in out Root_Buffer_Type'Class; Arg : Label);
      type Same is new Label with null record;
      type Colored is new Label with record
         Color : Character := 'r';
      end record;

      type Hidden is tagged private;
      type Named is interface;
      type Extended is new Hidden and Named with private;
   private
      type Hidden is tagged record
         Secret : Boolean := True;
      end record;
      type Extended is new Hidden and Named with record
         More : Integer := 4;
      end record;
   end Shapes;

   package body Shapes is
      procedure Put_Label
        (Buffer : in out Root_Buffer_Type'Class; Arg : Label) is
      begin
         Buffer.Put ("label" & Arg.Size'Image);
      end Put_Label;
   end Shapes;
   use Shapes;

   generic
      type T is new Shape with private;
   package Doubled is
      type Pair is new T with record
         Other : T;
      end record;
   end Doubled;
   package Double_Circles is new Doubled (Circle);

   procedure Show (S : Shape'Class) is
   begin
      Put_Line (S'Image);
   end Show;

   function Ends_In (S : String) return String is
     (S (S'Last - 13 .. S'Last));

   type Shape_Ref is access all Shape'Class;

   protected type Counter (Step : Integer) is
      procedure Up;
      function Value return Integer;
   private
      Count : Integer := 0;
      Last  : Dot;
   end Counter;
   protected body Counter is
      procedure Up is
      begin
         Count := Count + Step;
      end Up;
      function Value return Integer is (Count);
   end Counter;

   protected Single is
      procedure Set;
   private
      Is_Set : Boolean := False;
   end Single;
   protected body Single is
      procedure Set is
      begin
         Is_Set := True;
      end Set;
   end Single;

   protected type Nothing is
      procedure Do_Nothing;
   end Nothing;
   protected body Nothing is
      procedure Do_Nothing is null;
   end Nothing;

   task type Worker (Rank : Integer);
   task body Worker is
   begin
      null;
   end Worker;

   type Holder is limited record
      C : Counter (5);
      N : Nothing;
   end record;

   Ref  : constant Shape_Ref := new Dot;
   L    : constant Label'Class := Colored'(Size => 7, Color => 'g');
   E    : Extended;
   N    : constant Named'Class := E;
   P    : Double_Circles.Pair;
   C    : Counter (2);
   H    : Holder;
   W    : Worker (6);
   Buf  : Ada.Strings.Text_Buffers.Unbounded.Buffer_Type;
begin
   Show (Circle'(Id => 5, Radius => 6));
   Show (Ref.all);
   Show (P);
   Put_Line (Ref.all'Image);
   Put_Line (Shape'Class'Image (P));
   Put_Line (L'Image);
   Put_Line (Label'Class (Same'(Size => 8))'Image);
   Put_Line (N'Image);
   Shape'Class'Put_Image (Buf, Ref.all);
   Put_Line (Buf.Get);

   --  Specific types
   Put_Line (Dot'Image ((others => <>)));
   Put_Line (Same'Image ((Size => 8)));
   Put_Line (Colored (L)'Image);
   Put_Line (E'Image);

   C.Up;
   Put_Line (C'Image);
   Single.Set;
   Put_Line (Single'Image);
   Put_Line (H'Image);
   declare
      Text : constant String := W'Image;
   begin
      --  The number of the task is not always the same
      Put_Line (Text (1 .. 6) & "..."
                & Text (Text'Last - 16 .. Text'Last));
   end;

   --  A clause that is not in a package
   declare
      type Local is tagged record
         A : Integer := 1;
      end record;
      procedure Put_Local
        (Buffer : in out Root_Buffer_Type'Class; X : Local) is
      begin
         Buffer.Put ("local" & X.A'Image);
      end Put_Local;
      for Local'Put_Image use Put_Local;
      X : Local;
   begin
      Put_Line (X'Image);
      Put_Line (Ends_In (Local'Class (X)'Image));
   end;
end Classes;
