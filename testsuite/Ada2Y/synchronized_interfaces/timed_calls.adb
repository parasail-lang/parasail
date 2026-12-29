--  Timed and conditional calls through an interface, RM 9.7.2, 9.7.3
with Ada.Text_IO; use Ada.Text_IO;
procedure Timed_Calls is
   package Sources is
      type Source is limited interface;
      procedure Get (S : in out Source; N : out Integer) is abstract;
      procedure Skip (S : in out Source; Count : Integer) is null;
      type Source_Ref is access all Source'Class;

      --  Get is an entry
      protected type Gate is new Source with
         entry Get (N : out Integer);
         procedure Open (To : Integer);
      private
         Is_Open : Boolean := False;
         Value   : Integer := 0;
      end Gate;

      --  Get is a protected procedure, and Skip is an entry that is closed
      protected type Cell is new Source with
         procedure Get (N : out Integer);
         entry Skip (Count : Integer);
      end Cell;

      task type Server is new Source with
         entry Get (N : out Integer);
      end Server;

      type Counter is limited new Source with record
         Count : Integer := 0;
      end record;
      procedure Get (S : in out Counter; N : out Integer);

      --  Overrides the procedure of its parent
      type Doubler is new Counter with null record;
      procedure Get (S : in out Doubler; N : out Integer);
   end Sources;

   package body Sources is
      protected body Gate is
         entry Get (N : out Integer) when Is_Open is
         begin
            N := Value;
            Is_Open := False;
         end Get;
         procedure Open (To : Integer) is
         begin
            Value := To;
            Is_Open := True;
         end Open;
      end Gate;

      protected body Cell is
         procedure Get (N : out Integer) is
         begin
            N := 55;
         end Get;
         entry Skip (Count : Integer) when False is
         begin
            null;
         end Skip;
      end Cell;

      task body Server is
      begin
         accept Get (N : out Integer) do
            N := 77;
         end Get;
      end Server;

      procedure Get (S : in out Counter; N : out Integer) is
      begin
         S.Count := S.Count + 1;
         N := S.Count;
      end Get;

      procedure Get (S : in out Doubler; N : out Integer) is
      begin
         S.Count := S.Count + 1;
         N := 2 * S.Count;
      end Get;
   end Sources;
   use Sources;

   procedure Try (Name : String; S : in out Source'Class; Wait : Duration) is
      N : Integer := 0;
   begin
      Put (Name & ":");
      select
         S.Get (N);
         Put (N'Image);
      else
         Put (" else");
      end select;
      select
         Get (N => N, S => S);
         Put (N'Image);
      or
         delay Wait;
         Put (" delay");
      end select;
      select
         Skip (S, 1);
         Put (" skipped");
      else
         Put (" not skipped");
      end select;
      New_Line;
   end Try;

   G : aliased Gate;
   C : aliased Cell;
   K : aliased Counter;
   D : aliased Doubler;
   T : aliased Server;
   N : Integer := 0;

   function Next return Source_Ref is
   begin
      Put ("Next ");
      return K'Access;
   end Next;
begin
   Try ("closed gate", G, 0.01);
   G.Open (5);
   Try ("open gate", G, 0.01);
   Try ("cell", C, 0.0);
   Try ("counter", K, 0.0);
   Try ("doubler", D, 0.0);
   select
      Source'Class (T).Get (N);
      Put_Line ("server:" & N'Image);
   or
      delay 20.0;
      Put_Line ("server: delay");
   end select;

   --  The prefix is evaluated once
   select
      Next.Get (N);
      Put_Line (N'Image);
   else
      Put_Line ("else");
   end select;
end Timed_Calls;
