--  Where objects are initialized by default.  GNAT does not check the
--  allocator, and its message is another one.
with Ada.Characters.Handling;
with Ada.Text_IO; use Ada.Text_IO;
with Ada.Assertions; use Ada.Assertions;
with Ada.Finalization;
with Ada.Exceptions; use Ada.Exceptions;
procedure Objects is
   Accept_All : Boolean := True;

   package Tokens is
      type Token is private
        with Default_Initial_Condition => Is_New (Token);
      function Is_New (T : Token) return Boolean;
      function Made (N : Integer) return Token;

      type Text (Size : Natural) is private
        with Default_Initial_Condition => Size > 0 and Is_Blank (Text);
      function Is_Blank (T : Text) return Boolean;

      type Tracked is new Ada.Finalization.Controlled with private
        with Default_Initial_Condition => Count (Tracked) = 7;
      function Count (T : Tracked) return Integer;

      type Lock is limited private
        with Default_Initial_Condition => Is_Free (Lock);
      function Is_Free (L : Lock) return Boolean;
   private
      type Token is record
         N : Integer := 0;
      end record;
      type Text (Size : Natural) is record
         Chars : String (1 .. Size) := (others => ' ');
      end record;
      type Tracked is new Ada.Finalization.Controlled with record
         N : Integer := 1;
      end record;
      overriding procedure Initialize (T : in out Tracked);
      type Lock is limited record
         Is_Taken : Boolean := False;
      end record;
   end Tokens;

   package body Tokens is
      function Is_New (T : Token) return Boolean is
      begin
         Put ("Is_New" & T.N'Image & ";");
         return T.N = 0 and Accept_All;
      end Is_New;
      function Made (N : Integer) return Token is ((N => N));
      function Is_Blank (T : Text) return Boolean is
      begin
         Put ("Is_Blank" & T.Size'Image & ";");
         return (for all C of T.Chars => C = ' ');
      end Is_Blank;
      function Count (T : Tracked) return Integer is
      begin
         Put ("Count;");
         return T.N;
      end Count;
      overriding procedure Initialize (T : in out Tracked) is
      begin
         Put ("Initialize;");
         T.N := 7;
      end Initialize;
      function Is_Free (L : Lock) return Boolean is
      begin
         Put ("Is_Free;");
         return not L.Is_Taken;
      end Is_Free;
   end Tokens;
   use Tokens;

   type Shape (Is_Named : Boolean := False) is record
      First  : Token;
      Second : Token := Made (2);
      case Is_Named is
         when True  => Name : Text (3);
         when False => null;
      end case;
   end record;
   type Row is array (Positive range <>) of Token;
   type Token_Access is access Token;

   function Make return Token is
   begin
      return Result : Token do
         Put (" in Make;");
      end return;
   end Make;

   protected Safe is
      procedure Look;
   private
      Inside : Token;
   end Safe;
   protected body Safe is
      procedure Look is
      begin
         Put_Line (if Inside = Made (0) then " protected" else " wrong");
      end Look;
   end Safe;
begin
   Safe.Look;
   declare X : Token; begin Put_Line (" object"); end;
   declare X : Token := Made (1); begin Put_Line (" no default"); end;
   declare X : Text (4); begin Put_Line (" discriminant"); end;
   declare X : Tracked; begin Put_Line (" controlled"); end;
   declare X : Lock; begin Put_Line (" limited"); end;
   declare X : Shape; begin Put_Line (" record"); end;
   declare X : Shape (True); begin Put_Line (" with a variant"); end;
   declare
      X : Shape := (False, First => <>, Second => Made (3));
   begin
      Put_Line (" box");
      X := (False, Made (4), Second => <>);
      Put_Line (" box for a component with a default");
   end;
   declare
      X : Row (1 .. 3);
   begin
      Put_Line (" array");
      X := (2 => Made (1), others => <>);
      Put_Line (" boxes");
   end;
   declare X : Row (3 .. 2); begin Put_Line (" null array"); end;
   declare
      X : Token_Access := new Token;
   begin
      Put_Line (" allocator");
      X := new Token'(Made (5));
      Put_Line (" with a value");
   end;
   declare X : Token := Make; begin Put_Line (" function"); end;
   begin
      declare X : Text (0); begin Put_Line ("wrong"); end;
   exception
      when E : Assertion_Error =>
         --  The compiler might fold the case of names
         Put_Line (Ada.Characters.Handling.To_Lower (Exception_Message (E)));
   end;
   Accept_All := False;
   begin
      declare X : Shape; begin Put_Line ("wrong"); end;
   exception
      when Assertion_Error => Put_Line (" Assertion_Error");
   end;
end Objects;
