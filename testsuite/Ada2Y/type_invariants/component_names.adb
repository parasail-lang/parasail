--  The components of a type are directly visible in its aspects, also if
--  another declaration has the same name, RM 13.1.1 (12)
with Ada.Text_IO; use Ada.Text_IO;
with Ada.Assertions;
procedure Component_Names is
   High  : constant Integer := -1;
   Items : constant Integer := -2;

   package P is
      type Span is private;
      type Buffer (Size : Natural) is private;
      function Make (Low, High : Integer) return Span;
      procedure Fill (B : in out Buffer; Count : Integer);
   private
      type Span is record
         Low, High : Integer := 0;
      end record
        with Type_Invariant => Low <= High and then Span.Low >= 0;

      type Numbers is array (Positive range <>) of Integer;

      type Buffer (Size : Natural) is record
         Count : Integer := 0;
         Items : Numbers (1 .. Size) := (others => 0);
      end record
        with Type_Invariant => Count in 0 .. Size
          and then (for all I in Items'Range => Items (I) = 0 or I <= Count);

      Low : constant Integer := 1000;
   end P;

   package body P is
      function Make (Low, High : Integer) return Span is
        ((Low => Low, High => High));

      procedure Fill (B : in out Buffer; Count : Integer) is
      begin
         B.Count := Count;
      end Fill;
   end P;

   type Shape (Is_Round : Boolean := False) is record
      case Is_Round is
         when True  => Radius : Integer;
         when False => Width, Height : Integer;
      end case;
   end record
     with Dynamic_Predicate =>
       (if Is_Round then Radius > 0 else Width > 0 and Height > 0);

   type Root is tagged record
      A : Integer := 1;
   end record
     with Dynamic_Predicate => A > 0;

   type Child is new Root with record
      B : Integer := 1;
   end record
     with Dynamic_Predicate => B > Child.A;

   procedure Try (Name : String; Action : access procedure) is
   begin
      Action.all;
      Put_Line (Name & ": passed");
   exception
      when Ada.Assertions.Assertion_Error =>
         Put_Line (Name & ": failed check");
   end Try;

   procedure Good_Span is
      S : constant P.Span := P.Make (1, 2);
   begin
      null;
   end Good_Span;

   procedure Bad_Span is
      S : constant P.Span := P.Make (2, 1);
   begin
      null;
   end Bad_Span;

   procedure Good_Fill is
      B : P.Buffer (3);
   begin
      P.Fill (B, 3);
   end Good_Fill;

   procedure Bad_Fill is
      B : P.Buffer (3);
   begin
      P.Fill (B, 4);
   end Bad_Fill;

   procedure Good_Shape is
      S : constant Shape := (Is_Round => True, Radius => 1);
   begin
      null;
   end Good_Shape;

   procedure Bad_Shape is
      S : constant Shape := (Is_Round => False, Width => 1, Height => High);
   begin
      null;
   end Bad_Shape;

   procedure Good_Child is
      C : constant Child := (A => 1, B => 2);
   begin
      null;
   end Good_Child;

   procedure Bad_Child is
      C : constant Child := (A => 2, B => 2);
   begin
      null;
   end Bad_Child;
begin
   Try ("Good_Span", Good_Span'Access);
   Try ("Bad_Span", Bad_Span'Access);
   Try ("Good_Fill", Good_Fill'Access);
   Try ("Bad_Fill", Bad_Fill'Access);
   Try ("Good_Shape", Good_Shape'Access);
   Try ("Bad_Shape", Bad_Shape'Access);
   Try ("Good_Child", Good_Child'Access);
   Try ("Bad_Child", Bad_Child'Access);
end Component_Names;
