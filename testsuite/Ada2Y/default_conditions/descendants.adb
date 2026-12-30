--  The conditions of ancestors, and which operations they call
with Ada.Text_IO; use Ada.Text_IO;
procedure Descendants is
   package Tools is
      type Tool is abstract tagged private
        with Default_Initial_Condition => Is_Clean (Tool) and Weighed (Tool);
      function Is_Clean (T : Tool) return Boolean is abstract;
      function Weighed (T : Tool'Class) return Boolean;

      type Drill is new Tool with private;
      overriding function Is_Clean (D : Drill) return Boolean;

      type Saw is new Tool with private
        with Default_Initial_Condition => Is_Sharp (Saw);
      overriding function Is_Clean (S : Saw) return Boolean;
      function Is_Sharp (S : Saw) return Boolean;

      type Id is private with Default_Initial_Condition => Is_Zero (Id);
      function Is_Zero (I : Id) return Boolean;
   private
      type Tool is abstract tagged null record;
      type Drill is new Tool with null record;
      type Saw is new Tool with null record;
      type Id is new Integer with Default_Value => 0;
   end Tools;

   package body Tools is
      function Show (Name : String) return Boolean is
      begin
         Put (Name & ";");
         return True;
      end Show;
      function Weighed (T : Tool'Class) return Boolean is (Show ("Weighed"));
      overriding function Is_Clean (D : Drill) return Boolean is
        (Show ("Clean drill"));
      overriding function Is_Clean (S : Saw) return Boolean is
        (Show ("Clean saw"));
      function Is_Sharp (S : Saw) return Boolean is (Show ("Sharp saw"));
      function Is_Zero (I : Id) return Boolean is (Show ("Zero Id"));
   end Tools;
   use Tools;

   type Chain_Saw is new Saw with record
      Length : Integer := 30;
   end record;
   overriding function Is_Sharp (S : Chain_Saw) return Boolean;

   function Is_Sharp (S : Chain_Saw) return Boolean is
   begin
      Put ("Sharp chain saw" & S.Length'Image & ";");
      return True;
   end Is_Sharp;

   package Ids is
      type Other_Id is new Id;
      overriding function Is_Zero (I : Other_Id) return Boolean;
   end Ids;
   package body Ids is
      overriding function Is_Zero (I : Other_Id) return Boolean is
      begin
         Put ("Zero Other_Id;");
         return False;
      end Is_Zero;
   end Ids;
   use Ids;
   type Third_Id is new Other_Id;
   type Any_Tool is access Tool'Class;
   T : Any_Tool;
begin
   declare X : Drill; begin Put_Line (" Drill"); end;
   declare X : Saw; begin Put_Line (" Saw"); end;
   declare X : Chain_Saw; begin Put_Line (" Chain_Saw"); end;
   declare
      X : Chain_Saw := (Saw with Length => 40);
   begin
      Put_Line (" extension aggregate");
   end;
   T := new Chain_Saw;
   Put_Line (" class-wide access type");
   declare X : Id; begin Put_Line (" Id"); end;
   declare X : Other_Id; begin Put_Line (" Other_Id"); end;
   declare X : Third_Id; begin Put_Line (" Third_Id"); end;
end Descendants;
