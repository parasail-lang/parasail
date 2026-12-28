with Ada.Assertions; use Ada.Assertions;
with Ada.Text_IO; use Ada.Text_IO;
--  Invariants are checked before the end of a protected action or rendezvous
--  for the visible entries and protected subprograms of a package.
procedure Protected_Units is
   package Pkg is
      type T is private with Type_Invariant => Is_Good (T);
      function Is_Good (X : T) return Boolean;
      function Make (N : Integer) return T;
      function Value (X : T) return Integer;
      protected Box is
         procedure Set (X : in out T; N : Integer);
         function Get (N : Integer) return T;
         entry Pass (X : in out T; N : Integer);
         entry Fill (1 .. 2) (X : out T; N : Integer);
         procedure Run (N : Integer);
      private
         procedure Hidden (X : in out T; N : Integer);
         Count : Integer := 0;
      end Box;
      task Server is
         entry Change (X : in out T; N : Integer);
         entry Stop;
      end Server;
   private
      type T is record
         N : Integer := 1;
      end record;
      function Is_Good (X : T) return Boolean is (X.N > 0);
      function Make (N : Integer) return T is ((N => N));
      function Value (X : T) return Integer is (X.N);
      protected Inner is
         procedure Set (X : in out T; N : Integer);
      end Inner;
   end Pkg;
   package body Pkg is
      protected body Inner is
         procedure Set (X : in out T; N : Integer) is begin X.N := N; end Set;
      end Inner;
      protected body Box is
         procedure Set (X : in out T; N : Integer) is begin X.N := N; end Set;
         function Get (N : Integer) return T is ((N => N));
         entry Pass (X : in out T; N : Integer) when Count = 0 is
         begin X.N := N; end Pass;
         entry Fill (for I in 1 .. 2) (X : out T; N : Integer) when True is
         begin X.N := N * I; end Fill;
         procedure Hidden (X : in out T; N : Integer) is
         begin X.N := N; end Hidden;
         procedure Run (N : Integer) is
            X : T;
         begin
            Hidden (X, N);
            Inner.Set (X, N);
         end Run;
      end Box;
      task body Server is
         Going : Boolean := True;
      begin
         while Going loop
            begin
               select
                  accept Change (X : in out T; N : Integer) do
                     X.N := N;
                  end Change;
               or
                  accept Stop do Going := False; end Stop;
               end select;
            exception
               when Assertion_Error => null;
            end;
         end loop;
      end Server;
   end Pkg;
   use Pkg;
   X : T := Make (5);
   procedure Try (Name : String; P : access procedure (N : Integer)) is
   begin
      for N in reverse 0 .. 1 loop
         begin
            P (N);
            Put_Line (Name & N'Image & ": no exception");
         exception
            when Assertion_Error => Put_Line (Name & N'Image & ": exception");
         end;
      end loop;
      X := Make (5);
   end Try;
   procedure P1 (N : Integer) is begin Box.Set (X, N); end P1;
   procedure P2 (N : Integer) is begin Put_Line (Value (Box.Get (N))'Image); end P2;
   procedure P3 (N : Integer) is begin Box.Pass (X, N); end P3;
   procedure P4 (N : Integer) is begin Box.Fill (2) (X, N); end P4;
   procedure P5 (N : Integer) is begin Box.Run (N); end P5;
   procedure P6 (N : Integer) is begin Server.Change (X, N); end P6;
begin
   Try ("procedure", P1'Access);
   Try ("function", P2'Access);
   Try ("entry", P3'Access);
   Try ("family", P4'Access);
   Try ("inside", P5'Access);
   Try ("task", P6'Access);
   Server.Stop;
end Protected_Units;
