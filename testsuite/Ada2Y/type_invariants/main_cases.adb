with Ada.Assertions; use Ada.Assertions;
with Ada.Text_IO; use Ada.Text_IO;
procedure Main_Cases is
   --  A specific invariant: which calls and objects are checked
   package P is
      type Even is private with Type_Invariant => Is_Even (Even);
      type Odd is private;                       --  0 is not odd
      function Is_Even (X : Even) return Boolean;
      function Make (N : Integer) return Even;
      function Value (X : Even) return Integer;
      procedure Add (X : in out Even; N : Integer);
      procedure Set (X : out Even; N : Integer);
      procedure Look (X : Even; Spoil : Boolean);
      procedure Direct (X : in out Even; N : Integer);
      procedure Fail (X : in out Even);
      function "*" (Left, Right : Even) return Even;
      function Quick (N : Integer) return Even;
      function Read_Only (X : Even) return Integer;
      Bad_Now : Boolean := False;

      package Inner is
         procedure Add_In_Inner (X : in out Even; N : Integer);
      private
         procedure Hidden_Add (X : in out Even; N : Integer);
      end Inner;
      procedure Use_Hidden (X : in out Even);
      function Make_Odd (N : Integer) return Odd;
   private
      type Even is record
         N : Integer := 0;
      end record;
      type Odd is record
         N : Integer := 0;
      end record
        with Type_Invariant => Odd.N mod 2 = 1;
      function Is_Even (X : Even) return Boolean is
        (X.N mod 2 = 0 and then not Bad_Now);
      function Quick (N : Integer) return Even is ((N => N));
      procedure Private_Add (X : in out Even; N : Integer);
      function Make_Odd (N : Integer) return Odd is ((N => N));
   end P;

   package body P is
      function Make (N : Integer) return Even is ((N => N));
      function Value (X : Even) return Integer is (X.N);
      procedure Private_Add (X : in out Even; N : Integer) is
      begin
         X.N := X.N + N;
      end Private_Add;
      procedure Add (X : in out Even; N : Integer) is
      begin
         Private_Add (X, 1);        --  No check here
         Private_Add (X, N - 1);
      end Add;
      procedure Set (X : out Even; N : Integer) is
      begin
         X := (N => N);
      end Set;
      procedure Look (X : Even; Spoil : Boolean) is
      begin
         Bad_Now := Spoil;          --  The parameter is checked at the end
      end Look;
      procedure Direct (X : in out Even; N : Integer) is
      begin
         if N = 0 then
            return;
         end if;
         X.N := X.N + N;
         return;
      end Direct;
      procedure Fail (X : in out Even) is
      begin
         X.N := 1;
         raise Program_Error with "not a failed check";
      end Fail;
      function "*" (Left, Right : Even) return Even is
        ((N => Left.N + Right.N + 1));
      function Read_Only (X : Even) return Integer is
      begin
         Bad_Now := True;           --  No check of parameters of mode in
         return X.N;
      end Read_Only;
      package body Inner is
         procedure Hidden_Add (X : in out Even; N : Integer) is
         begin
            X.N := X.N + N;
         end Hidden_Add;
         procedure Add_In_Inner (X : in out Even; N : Integer) is
         begin
            Hidden_Add (X, N);
         end Add_In_Inner;
      end Inner;
      procedure Use_Hidden (X : in out Even) is
      begin
         Private_Add (X, 1);
         Private_Add (X, 1);
      end Use_Hidden;
   end P;
   use P;

   generic
      with procedure Action;
   procedure Try (Name : String);
   procedure Try (Name : String) is
   begin
      Action;
      Put_Line (Name & ": no exception");
   exception
      when E : Assertion_Error | Program_Error =>
         Put_Line (Name & ": exception");
   end Try;

   X : Even;

   procedure A1 is begin X := Make (4); end A1;
   procedure A2 is begin X := Make (5); end A2;
   procedure A3 is begin Add (X, 2); end A3;
   procedure A4 is begin Add (X, 3); end A4;
   procedure A5 is begin Set (X, 7); end A5;
   procedure A6 is begin Look (X, False); end A6;
   procedure A7 is begin Look (X, True); end A7;
   procedure A8 is begin Direct (X, 1); end A8;
   procedure A9 is begin X := X * X; end A9;
   procedure B1 is begin X := Quick (9); end B1;
   procedure B2 is begin Inner.Add_In_Inner (X, 1); end B2;
   procedure B3 is begin Use_Hidden (X); end B3;
   procedure B4 is begin Fail (X); end B4;
   procedure B5 is
      Y : Even;
   begin
      if Value (Y) /= 0 then Put_Line ("wrong default"); end if;
   end B5;
   procedure B6 is
      Z : Odd;
   begin
      Put_Line ("not reached");
   end B6;
   procedure B7 is
      Z : Odd := Make_Odd (2);
   begin
      Put_Line ("not reached");
   end B7;
   procedure B8 is
      Z : Odd := Make_Odd (3);
   begin
      null;
   end B8;
   procedure T1 is new Try (A1);
   procedure T2 is new Try (A2);
   procedure T3 is new Try (A3);
   procedure T4 is new Try (A4);
   procedure T5 is new Try (A5);
   procedure T6 is new Try (A6);
   procedure T7 is new Try (A7);
   procedure T8 is new Try (A8);
   procedure T9 is new Try (A9);
   procedure U1 is new Try (B1);
   procedure U2 is new Try (B2);
   procedure U3 is new Try (B3);
   procedure U4 is new Try (B4);
   procedure U5 is new Try (B5);
   procedure U6 is new Try (B6);
   procedure U7 is new Try (B7);
   procedure U8 is new Try (B8);
begin
   T1 ("result, right");
   T2 ("result, wrong");
   T3 ("in out, right");
   T4 ("in out, wrong");
   X := Make (4);
   T5 ("out, wrong");
   X := Make (4);
   T6 ("in, right");
   T7 ("in, wrong");
   Bad_Now := False;
   X := Make (4);
   T8 ("return statement");
   X := Make (4);
   T9 ("operator");
   U1 ("expression function");
   X := Make (4);
   U2 ("nested package");
   X := Make (4);
   U3 ("private operations");
   U4 ("other exception");
   U5 ("default, right");
   U6 ("default, wrong");
   U7 ("completion, wrong");
   U8 ("completion, right");
   X := Make (4);
   Put_Line (Read_Only (X)'Image);
   U5 ("default, spoiled");
end Main_Cases;
