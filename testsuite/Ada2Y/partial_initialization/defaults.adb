--  An exception stops the default initialization of an object.  The parts
--  that are done are finalized in reverse order (RM 7.6.1), and nothing else.
--  +N is Initialize, !N is one that fails, -N is Finalize.
with Ada.Finalization; with Ada.Text_IO; use Ada.Text_IO;
procedure Defaults is
   Oops : exception;

   package Parts is
      Calls, Fail_At : Natural := 0;
      type Part is new Ada.Finalization.Limited_Controlled with record
         N : Natural := 0;
      end record;
      overriding procedure Initialize (P : in out Part);
      overriding procedure Finalize (P : in out Part);

      type Three is record
         A, B, C : Part;
      end record;
      type List is array (Positive range <>) of Part;
      type Nested is record
         X : Part;
         R : Three;
         Y : Part;
      end record;
      type Rows is array (1 .. 2, 1 .. 2) of Part;
      type Recs is array (1 .. 2) of Three;

      type Outer is new Ada.Finalization.Limited_Controlled with record
         A, B : Part;
      end record;
      overriding procedure Initialize (P : in out Outer);
      overriding procedure Finalize (P : in out Outer);
      type Extended is new Outer with record
         C, D : Part;
      end record;
      type Variant (Big : Boolean := True) is record
         A : Part;
         case Big is
            when True  => B, C : Part;
            when False => D : Part;
         end case;
      end record;
      type Three_Ptr is access Three;
   end Parts;

   package body Parts is
      procedure Next (N : out Natural) is
      begin
         Calls := Calls + 1;
         if Calls = Fail_At then
            Put (" !" & Integer'Image (Calls) (2 .. Integer'Image (Calls)'Last));
            raise Oops;
         end if;
         N := Calls;
         Put (" +" & Integer'Image (N) (2 .. Integer'Image (N)'Last));
      end Next;

      procedure Initialize (P : in out Part) is
      begin
         Next (P.N);
      end Initialize;
      procedure Finalize (P : in out Part) is
      begin
         Put (" -" & Integer'Image (P.N) (2 .. Integer'Image (P.N)'Last));
      end Finalize;
      procedure Initialize (P : in out Outer) is
         Ignore : Natural;
      begin
         Next (Ignore);
      end Initialize;
      procedure Finalize (P : in out Outer) is
      begin
         Put (" -outer");
      end Finalize;
   end Parts;
   use Parts;

   generic
      type T (<>) is limited private;
      with procedure Declare_One;
      Name : String;
   procedure Try (Last : Natural);
   procedure Try (Last : Natural) is
   begin
      for I in 1 .. Last loop
         Calls := 0;
         Fail_At := I;
         Put (Name & ":");
         begin
            Declare_One;
            Put_Line (" done");
         exception
            when Oops => Put_Line (" oops");
         end;
      end loop;
      Fail_At := 0;
   end Try;

   procedure A_Record is X : Three; begin Put (" ;"); end A_Record;
   procedure An_Array is X : List (1 .. 3); begin Put (" ;"); end An_Array;
   procedure A_Nested is X : Nested; begin Put (" ;"); end A_Nested;
   procedure A_Matrix is X : Rows; begin Put (" ;"); end A_Matrix;
   procedure Some_Recs is X : Recs; begin Put (" ;"); end Some_Recs;
   procedure An_Outer is X : Outer; begin Put (" ;"); end An_Outer;
   procedure An_Extended is X : Extended; begin Put (" ;"); end An_Extended;
   procedure A_Variant is
      X : Variant; Y : Variant (False);
   begin Put (" ;"); end A_Variant;
   procedure Two_Objects is
      X : Part; Y : Three;
   begin Put (" ;"); end Two_Objects;

   procedure Try_Record is new Try (Three, A_Record, "record");
   procedure Try_Array is new Try (List, An_Array, "array");
   procedure Try_Nested is new Try (Nested, A_Nested, "nested");
   procedure Try_Matrix is new Try (Rows, A_Matrix, "matrix");
   procedure Try_Recs is new Try (Recs, Some_Recs, "array of records");
   procedure Try_Outer is new Try (Outer, An_Outer, "controlled record");
   procedure Try_Extended is new Try (Extended, An_Extended, "extension");
   procedure Try_Variant is new Try (Variant, A_Variant, "variant");
   procedure Try_Two is new Try (Part, Two_Objects, "two objects");
begin
   Try_Record (4);
   Try_Array (4);
   Try_Nested (6);
   Try_Matrix (5);
   Try_Recs (7);
   Try_Outer (4);
   Try_Extended (6);
   Try_Variant (6);
   Try_Two (5);
end Defaults;
