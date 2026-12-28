with Ada.Assertions; use Ada.Assertions;
with Ada.Text_IO; use Ada.Text_IO;
procedure Class_Wide is
   --  Class-wide invariants apply to each descendant, with its operations
   package P is
      type Shape is abstract tagged private
        with Type_Invariant'Class => Area (Shape) >= 0;
      function Area (S : Shape) return Integer is abstract;
      procedure Resize (S : in out Shape; By : Integer) is abstract;

      type Priced is interface
        with Type_Invariant'Class => Price (Priced) < 1000;
      function Price (P : Priced) return Integer is abstract;

      type Counter is tagged private
        with Type_Invariant'Class => Count (Counter) <= Limit (Counter);
      function Count (C : Counter) return Integer;
      function Limit (C : Counter) return Integer;
      procedure Add (C : in out Counter; N : Integer);
   private
      type Shape is abstract tagged null record;
      type Counter is tagged record
         N : Integer := 0;
      end record;
   end P;

   package body P is
      function Count (C : Counter) return Integer is (C.N);
      function Limit (C : Counter) return Integer is (10);
      procedure Add (C : in out Counter; N : Integer) is
      begin
         C.N := C.N + N;
      end Add;
   end P;

   package Q is
      type Square is new P.Shape with private;
      function Area (S : Square) return Integer;
      procedure Resize (S : in out Square; By : Integer);

      type Sticker is new P.Shape and P.Priced with private;
      function Area (S : Sticker) return Integer is (1);
      function Price (S : Sticker) return Integer;
      procedure Resize (S : in out Sticker; By : Integer);

      type Big_Counter is new P.Counter with private
        with Type_Invariant => Extra (Big_Counter) /= 13;
      function Extra (C : Big_Counter) return Integer;
      function Limit (C : Big_Counter) return Integer is (100);
      procedure Add (C : in out Big_Counter; N : Integer);

      --  A record extension: only primitive operations are checked
      type Frame is new P.Shape with record
         Side : Integer := 1;
      end record;
      function Area (S : Frame) return Integer is (S.Side);
      procedure Resize (S : in out Frame; By : Integer);
      package Other is
         procedure Not_Primitive (S : in out Frame; By : Integer);
      end Other;
   private
      type Square is new P.Shape with record
         Side : Integer := 1;
      end record;
      type Sticker is new P.Shape and P.Priced with record
         Cost : Integer := 1;
      end record;
      type Big_Counter is new P.Counter with record
         E : Integer := 0;
      end record;
   end Q;

   package body Q is
      function Area (S : Square) return Integer is (S.Side * abs S.Side);
      procedure Resize (S : in out Square; By : Integer) is
      begin
         S.Side := S.Side + By;
      end Resize;
      function Price (S : Sticker) return Integer is (S.Cost);
      procedure Resize (S : in out Sticker; By : Integer) is
      begin
         S.Cost := S.Cost * By;
      end Resize;
      function Extra (C : Big_Counter) return Integer is (C.E);
      procedure Add (C : in out Big_Counter; N : Integer) is
      begin
         C.E := N;
         P.Counter (C) := P.Counter (C);
      end Add;
      procedure Resize (S : in out Frame; By : Integer) is
      begin
         S.Side := S.Side + By;
      end Resize;
      package body Other is
         procedure Not_Primitive (S : in out Frame; By : Integer) is
         begin
            S.Side := S.Side + By;
         end Not_Primitive;
      end Other;
   end Q;
   use P, Q;

   generic
      with procedure Action (N : Integer);
      Good, Bad : Integer;
   procedure Try (Name : String);
   procedure Try (Name : String) is
   begin
      for K in 1 .. 2 loop
         begin
            Action (if K = 1 then Good else Bad);
            Put_Line (Name & (if K = 1 then ", good" else ", bad")
                      & ": no exception");
         exception
            when Assertion_Error =>
               Put_Line (Name & (if K = 1 then ", good" else ", bad")
                         & ": exception");
         end;
      end loop;
   end Try;

   procedure A1 (N : Integer) is X : Square; begin Resize (X, N); end A1;
   procedure A2 (N : Integer) is X : Sticker; begin Resize (X, N); end A2;
   procedure A3 (N : Integer) is X : Counter; begin Add (X, N); end A3;
   procedure A4 (N : Integer) is X : Big_Counter; begin Add (X, N); end A4;
   procedure A5 (N : Integer) is X : Frame; begin Resize (X, N); end A5;
   procedure A6 (N : Integer) is
      X : Frame;
   begin
      Other.Not_Primitive (X, N);
   end A6;
   procedure A7 (N : Integer) is
      X : Square;
   begin
      Resize (Shape'Class (X), N);
   end A7;
   procedure T1 is new Try (A1, 2, -5);
   procedure T2 is new Try (A2, 2, 1000);
   procedure T3 is new Try (A3, 10, 11);
   procedure T4 is new Try (A4, 12, 13);
   procedure T5 is new Try (A5, 2, -5);
   procedure T6 is new Try (A6, 2, -5);
   procedure T7 is new Try (A7, 2, -5);
begin
   T1 ("private extension");
   T2 ("interface");
   T3 ("the type itself");
   T4 ("specific invariant of a descendant");
   T5 ("record extension");
   T6 ("not a primitive operation");
   T7 ("dispatching call");
end Class_Wide;
