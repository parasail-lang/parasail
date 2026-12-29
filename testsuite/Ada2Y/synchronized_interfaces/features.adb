--  Formal interfaces, deallocation, and containers of references
with Ada.Text_IO; use Ada.Text_IO;
with Ada.Unchecked_Deallocation;
with Ada.Containers.Vectors;
procedure Features is
   package P is
      type Buffer is synchronized interface;
      function Size (B : Buffer) return Natural is abstract;
      procedure Put (B : in out Buffer; N : Integer) is abstract;
      type Named is limited interface;
      function Name (B : Named) return String is abstract;
      type Both is synchronized interface and Buffer and Named;
      protected type Cell is new Both with
         procedure Put (N : Integer);
         function Size return Natural;
         function Name return String;
      private
         V : Natural := 0;
      end Cell;
      task type Worker is new Both with
         entry Put (N : Integer);
      end Worker;
      function Size (W : Worker) return Natural is (5);
      function Name (W : Worker) return String is ("worker");
      type Ref is access all Both'Class;
   end P;
   package body P is
      protected body Cell is
         procedure Put (N : Integer) is begin V := V + N; end Put;
         function Size return Natural is (V);
         function Name return String is ("cell");
      end Cell;
      task body Worker is
      begin
         loop
            select accept Put (N : Integer) do Put_Line ("got" & N'Image); end Put;
            or terminate; end select;
         end loop;
      end Worker;
   end P;
   use P;

   generic
      type T is synchronized interface and Buffer;
      with function Text (X : T'Class) return String;
   package Show is
      procedure Show_It (X : in out T'Class; Times : Positive);
   end Show;
   package body Show is
      procedure Show_It (X : in out T'Class; Times : Positive) is
      begin
         for I in 1 .. Times loop
            X.Put (I);
         end loop;
         Put_Line (Text (X) & X.Size'Image);
      end Show_It;
   end Show;
   function Name_Of (X : Both'Class) return String is (X.Name);
   package Show_Both is new Show (Both, Name_Of);

   generic
      type T is synchronized new Buffer with private;
      type T_Ref is access T;
      with procedure Free (X : in out T_Ref) is <>;
   procedure Use_One;
   procedure Use_One is
      X : T_Ref := new T;
   begin
      X.Put (4);
      Put_Line (X.Size'Image);
      Free (X);
      Put_Line (Boolean'Image (X = null));
   end Use_One;
   type Cell_Ref is access Cell;
   procedure Free is new Ada.Unchecked_Deallocation (Cell, Cell_Ref);
   procedure Use_Cell is new Use_One (Cell, Cell_Ref);

   procedure Free is new Ada.Unchecked_Deallocation (Both'Class, Ref);
   package Refs is new Ada.Containers.Vectors (Positive, Ref);
   V : Refs.Vector;
   C : Cell;
   W : Worker;
begin
   Show_Both.Show_It (C, 3);
   Show_Both.Show_It (W, 2);
   Use_Cell;
   V.Append (new Cell);
   V.Append (new Worker);
   for R of V loop
      Put_Line (declare N : constant String := R.Name; begin N & N'Length'Image);
      Put_Line (if R.all in Named'Class and then R.Name = "cell" then "a cell" elsif R.all in Buffer'Class then "a buffer" else "?");
   end loop;

   Free (V (1));
   Put_Line (Boolean'Image (V (1) = null));
end Features;
