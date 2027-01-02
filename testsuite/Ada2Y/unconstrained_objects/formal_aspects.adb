--  The aspect Constrained of formal parameters and formal objects
with Ada.Text_IO; use Ada.Text_IO;
procedure Formal_Aspects is
   subtype Flex is String with Constrained => False;
   procedure Grow (S : in out String with Constrained => False) is
   begin
      S := S & "!";
      Put_Line (S & S'Constrained'Image);
   end Grow;
   procedure Grow_2 (S : in out Flex) is
   begin
      S := S & "?";
      Put_Line (S & S'Constrained'Image);
   end Grow_2;
   procedure Keep (S : in out String with Constrained => True) is
   begin
      Put_Line (S'Constrained'Image);
      S := "xyz";
   end Keep;
   procedure Outer (S : in out String) is
      X : Boolean := True;
   begin
      Put_Line (S'Constrained'Image);
      begin
         Grow (S);
         Grow_2 (S);
      exception
         when Constraint_Error => Put_Line ("constrained " & S);
      end;
      Keep (S);
   exception
      when Constraint_Error => Put_Line ("kept " & S);
   end Outer;
   function Fun
     (S : in out String with Constrained => False; N : Natural := 0)
      return Natural is
   begin
      S := S & "f";
      return S'Length;
   end Fun;
   generic
      with procedure Update (S : in out String);
   procedure Gen;
   procedure Gen is
      T : String := "abc";
      U : String;
   begin
      Update (U);
      Put_Line ("U " & U);
      Update (T);
      Put_Line ("T " & T);
   exception
      when Constraint_Error => Put_Line ("ok " & T);
   end Gen;
   procedure Inst is new Gen (Grow);
   procedure Nul (S : in out String with Constrained => False) is null;

   generic
      X : in out String with Constrained => False;
   package Free_Log is
      procedure Add (S : String);
   end Free_Log;

   package body Free_Log is
      procedure Add (S : String) is
      begin
         X := X & S;
         Put_Line (X & X'Constrained'Image);
      end Add;
   end Free_Log;

   generic
      X : in out String with Constrained => True;
   procedure Set_Fixed (S : String);

   procedure Set_Fixed (S : String) is
   begin
      X := S;
      Put_Line (X & X'Constrained'Image);
   end Set_Fixed;

   task Server is
      entry Extend (S : in out String with Constrained => False);
   end Server;

   task body Server is
   begin
      loop
         select
            accept Extend (S : in out String with Constrained => False) do
               S := S & "e";
            end Extend;
         or
            terminate;
         end select;
      end loop;
   end Server;

   protected Guard is
      procedure Extend
        (S : in out String with Constrained => False; N : Integer)
        with Pre => N > 0;
   end Guard;

   protected body Guard is
      procedure Extend
        (S : in out String with Constrained => False; N : Integer) is
      begin
         S := S & N'Image;
      end Extend;
   end Guard;

   --  Nothing is known about the actual parameter here

   procedure Try_Each (S : in out String) is
   begin
      begin
         Server.Extend (S);
         Put_Line ("Server " & S);
      exception
         when Constraint_Error => Put_Line ("not for Server");
      end;
      begin
         Guard.Extend (S, 1);
         Put_Line ("Guard " & S);
      exception
         when Constraint_Error => Put_Line ("not for Guard");
      end;
   end Try_Each;

   A : String := "abc" with Constrained => False;
   B : String := "abc";
   C : String;
begin
   Grow (A);
   Outer (A);
   Outer (B);
   Put_Line (Fun (N => 3, S => A)'Image);
   Inst;
   Nul (C);
   Try_Each (A);
   Try_Each (B);
   declare
      package Log_Of_A is new Free_Log (A);
      procedure Set_B is new Set_Fixed (B);
   begin
      Log_Of_A.Add ("log");
      Set_B ("xyz");
      Set_B ("long");
   exception
      when Constraint_Error => Put_Line ("B is " & B);
   end;
end Formal_Aspects;
