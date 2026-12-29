--  Attributes of tasks and abort statements for objects of the class of a task
--  interface.  GNAT rejects the names that need an implicit dereference.
with Ada.Text_IO; use Ada.Text_IO;
with Ada.Task_Identification; use Ada.Task_Identification;
procedure Task_Attributes is
   package A is
      type I1 is task interface;
      type I2 is task interface;
      type I3 is synchronized interface;
      type I4 is task interface and I1 and I3;
      type R4 is access all I4'Class;
      task type T is new I4 and I2 with
         entry E;
      end T;
      task type U is new I2 with
      end U;
   end A;
   package body A is
      task body T is
      begin
         accept E;
      end T;
      task body U is
      begin
         null;
      end U;
   end A;
   use A;
   X : aliased T;
   procedure Show (S : String; C, D : Boolean) is
   begin
      Put_Line (S & " " & C'Image & " " & D'Image);
   end Show;
   procedure P1 (X : I1'Class; Id : Task_Id) is
   begin
      Show ("1", X'Callable, X'Terminated);
      Put_Line (Boolean'Image (X'Identity = Id));
   end P1;
   procedure P2 (X : I2'Class; Id : Task_Id) is
   begin
      Show ("2", X'Callable, X'Terminated);
      Put_Line (Boolean'Image (X'Identity = Id));
   end P2;
   R : R4 := X'Unchecked_Access;
   function F return R4 is (R);
   generic
      type TI is task interface;
   package G is
      procedure S (X : TI'Class);
   end G;
   package body G is
      procedure S (X : TI'Class) is
      begin
         Show ("G", X'Callable, X'Terminated);
      end S;
   end G;
   package GI is new G (I2);
   package GJ is new G (I4);
   V : U;
begin
   P1 (X, X'Identity); P2 (X, X'Identity);
   Show ("R", R'Callable, R.all'Terminated);
   Put_Line (Boolean'Image (R.all'Identity = X'Identity));
   Put_Line (Boolean'Image (F'Identity = X'Identity));
   Show ("F", F'Callable, F.all'Terminated);
   GJ.S (X);
   X.E;
   abort R.all;
   abort F.all, V;
   delay 0.1;
   Show ("F", F'Callable, F.all'Terminated);
   GI.S (X); GI.S (V);
   P2 (V, V'Identity);
end Task_Attributes;
