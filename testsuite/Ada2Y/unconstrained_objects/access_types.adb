--  The aspect Constrained of access types, and X'Access
with Ada.Text_IO; use Ada.Text_IO;
procedure Access_Types is

   type Flexible is access all String with Constrained => False;
   type Child    is new Flexible;
   type Plain    is access all String;
   type Pool     is access String with Constrained => False;

   type Sized (Length : Natural := 0) is record
      Text : String (1 .. Length);
   end record;
   type Free_Sized is access all Sized with Constrained => False;
   type Kept_Sized is access all Sized with Constrained => True;
   type Any_Sized  is access all Sized;

   procedure Append (S : in out String) is
   begin
      S := S & "!";
   end Append;

   procedure As_Flexible (S : aliased in out String) is
      P : Flexible;
   begin
      P := S'Unchecked_Access;
      P.all := "longer";
      Put_Line (S);
   exception
      when Constraint_Error => Put_Line ("constrained: " & S);
   end As_Flexible;

   procedure As_Plain (S : aliased in out String) is
      P : Plain;
   begin
      P := S'Unchecked_Access;
      P.all := "zzzzzz";
      Put_Line (S);
   exception
      when Constraint_Error => Put_Line ("not constrained: " & S);
   end As_Plain;

   type Owner is record
      Link : Pool := new String'("");
   end record;

   Free  : aliased String := "abc" with Constrained => False;
   Kept  : aliased String := "abcdef" with Constrained => True;
   Link  : Child := Free'Access;
   Anon  : access String := Kept'Access;
   Text  : Pool := new String'("abc");
   Other : Pool;
   Own   : Owner;
   V     : aliased Sized;
   W     : aliased Sized (2);
   PV    : Free_Sized := V'Access;
   PW    : Kept_Sized := W'Access;
   QV    : Any_Sized  := V'Access;
   QW    : Any_Sized  := W'Access;
begin
   Link.all := "from Link";
   Put_Line (Free & Link'Length'Image & Link.all'Constrained'Image);
   Free := "shared";
   Put_Line (Link.all & Anon.all);

   As_Flexible (Free);
   As_Flexible (Kept);
   As_Plain (Free);
   As_Plain (Kept);

   Append (Text.all);
   Append (Text.all);
   Other := Text;
   Put_Line (Other.all);
   Other.all := "q";
   Text (1) := 'r';
   Put_Line (Text.all & Other.all);
   Own.Link.all := "own";
   Append (Own.Link.all);
   Put_Line (Own.Link.all);

   PV.all := (3, "abc");
   Put_Line (V.Text & PV.all'Constrained'Image & PW.all'Constrained'Image);
   Put_Line (QV.all'Constrained'Image & QW.all'Constrained'Image);
   begin
      PW.all := (1, "a");
      Put_Line ("not reached");
   exception
      when Constraint_Error => Put_Line ("W is constrained");
   end;
end Access_Types;
