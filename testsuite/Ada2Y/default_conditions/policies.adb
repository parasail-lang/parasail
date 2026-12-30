--  The assertion policy where the aspect is
with Ada.Text_IO; use Ada.Text_IO;
procedure Policies is
   function Show (Name : String) return Boolean is
   begin
      Put (Name & ";");
      return True;
   end Show;

   package Off is
      pragma Assertion_Policy (Default_Initial_Condition => Ignore);
      type Unchecked is tagged private
        with Default_Initial_Condition => Show ("wrong");
   private
      type Unchecked is tagged null record;
   end Off;

   package On is
      pragma Assertion_Policy (Check);
      type Checked is new Off.Unchecked with private
        with Default_Initial_Condition => Show ("Checked"),
             Type_Invariant => Show ("invariant");
   private
      pragma Assertion_Policy (Ignore);
      type Checked is new Off.Unchecked with null record;
   end On;
begin
   declare X : Off.Unchecked; begin Put_Line (" Off"); end;
   declare X : On.Checked; begin Put_Line (" On"); end;
end Policies;
