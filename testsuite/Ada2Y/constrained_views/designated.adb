--  An allocated object is constrained by its initial value, but a general
--  access type can also designate a variable that is not

with Ada.Text_IO; use Ada.Text_IO;

procedure Designated is

   subtype Size is Natural range 0 .. 40;

   type Message (Length : Size := 0) is record
      Text : String (1 .. Length);
   end record;

   type Pool_Access is access Message;
   type General_Access is access all Message;

   procedure Set (M : out Message; Text : String) is
   begin
      Put (if M'Constrained then "constrained: " else "unconstrained: ");
      M := (Text'Length, Text);
      Put_Line ('"' & M.Text & '"');
   exception
      when Constraint_Error =>
         Put_Line ("Constraint_Error");
   end Set;

   procedure Assign (P : access Message; Text : String) is
   begin
      Put (P.all'Constrained'Image & ' ');
      P.all := (Text'Length, Text);
      Put_Line (P.Text);
   exception
      when Constraint_Error =>
         Put_Line ("Constraint_Error");
   end Assign;

   procedure Assign_Aliased (M : aliased in out Message; Text : String) is
   begin
      Assign (M'Access, Text);
   end Assign_Aliased;

   Calls : Natural := 0;

   function Next (P : General_Access) return General_Access is
   begin
      Calls := Calls + 1;
      return P;
   end Next;

   package Hidden is
      type Secret is private;
      procedure Set (S : out Secret; Length : Natural);
      function Length (S : Secret) return Natural;
   private
      type Secret (Length : Size := 0) is record
         Text : String (1 .. Length);
      end record;
      function Length (S : Secret) return Natural is (S.Length);
   end Hidden;

   package body Hidden is
      procedure Set (S : out Secret; Length : Natural) is
      begin
         S := (Length, (others => '*'));
      end Set;
   end Hidden;

   type Secret_Access is access Hidden.Secret;

   Free  : aliased Message;
   Fixed : aliased Message (2) := (2, "--");
   Value : aliased constant Message := (1, "c");

   From_Pool : constant Pool_Access := new Message'(2, "--");
   Empty     : constant Pool_Access := new Message;
   Allocated : constant General_Access := new Message'(2, "--");
   To_Free   : constant General_Access := Free'Access;
   To_Fixed  : constant General_Access := Fixed'Access;
   To_Value  : constant access constant Message := Value'Access;
   Secret    : constant Secret_Access := new Hidden.Secret;
   Other     : Hidden.Secret;

begin
   Put_Line (From_Pool.all'Constrained'Image & Empty.all'Constrained'Image
     & Allocated.all'Constrained'Image & To_Free.all'Constrained'Image
     & To_Fixed.all'Constrained'Image & To_Value.all'Constrained'Image);

   Put_Line ("Assignments");
   begin
      Empty.all := (1, "x");
      Put_Line ("Not reached");
   exception
      when Constraint_Error =>
         Put_Line ("Constraint_Error");
   end;
   From_Pool.all := (2, "ab");
   Put_Line (From_Pool.Text);
   Assign (Allocated, "abc");
   Assign (Allocated, "cd");
   Assign (To_Free, "longer");
   Assign (To_Fixed, "longer");
   Assign (To_Fixed, "ef");
   Put_Line (Free.Text & Fixed.Text);

   --  An assignment to the variable itself changes nothing in this

   Fixed := (2, "gh");
   Free := (1, "i");
   Assign (To_Fixed, "longer");
   Assign (To_Free, "longer");

   Put_Line ("Actual parameters");
   Set (From_Pool.all, "longer");
   Set (Next (To_Free).all, "a variable");
   Set (Next (To_Fixed).all, "a variable");
   Set (Next (Allocated).all, "kl");
   Put_Line ("Calls:" & Calls'Image);
   Assign_Aliased (Free, "aliased");
   Assign_Aliased (Fixed, "aliased");

   Put_Line ("A partial view without discriminants");
   Hidden.Set (Secret.all, 4);
   Put_Line (Hidden.Length (Secret.all)'Image);
   Hidden.Set (Other, 7);
   Secret.all := Other;
   Put_Line (Hidden.Length (Secret.all)'Image);
end Designated;
