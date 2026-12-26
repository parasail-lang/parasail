--  Private types that are extended in a child

with Ada.Text_IO; use Ada.Text_IO;
procedure Hidden_Operations is
   package A is
      type Object is abstract tagged private;
      procedure Initialize (X : in out Object);
      function Is_Init (X : Object) return Boolean;
   private
      type Object is abstract tagged record
         Init : Boolean := False;
      end record;
   end A;
   package body A is
      procedure Initialize (X : in out Object) is begin X.Init := True; end Initialize;
      function Is_Init (X : Object) return Boolean is (X.Init);
   end A;
   package B is
      type Counting is abstract new A.Object with private;
      procedure Bump (X : in out Counting);
      function Value (X : Counting'Class) return Natural;
   private
      type Counting is abstract new A.Object with record
         Tally : Natural := 0;
      end record;
   end B;
   package body B is
      procedure Bump (X : in out Counting) is begin X.Tally := X.Tally + 1; end Bump;
      function Value (X : Counting'Class) return Natural is (X.Tally);
   end B;
   package C is
      type Modular is new B.Counting with record
         Max : Natural := 3;
      end record;
      procedure Bump (X : in out Modular);
   end C;
   package body C is
      procedure Bump (X : in out Modular) is
      begin
         B.Bump (B.Counting (X));
         X.Max := X.Max + 1;
      end Bump;
   end C;
   procedure Go (X : in out B.Counting'Class) is
   begin
      B.Bump (X);
      B.Initialize (X);
      Put_Line (B.Value (X)'Image & " " & B.Is_Init (X)'Image);
   end Go;
   M : C.Modular;
begin
   Go (M);
   Put_Line (M.Max'Image);
end Hidden_Operations;
