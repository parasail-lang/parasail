--  Calls through access discriminants, also by their simple name in the body
--  of a task or protected type
with Ada.Text_IO; use Ada.Text_IO;
procedure Access_Discriminants is
   protected type Gate is
      procedure Open (To : Integer);
   end Gate;
   protected body Gate is
      procedure Open (To : Integer) is
      begin
         Put_Line ("open" & To'Image);
      end Open;
   end Gate;

   task type Opener (G : access Gate; N : Integer);
   task body Opener is
   begin
      G.Open (N);
   end Opener;

   protected type Guard (G : access Gate) is
      procedure Go;
   end Guard;
   protected body Guard is
      procedure Go is
      begin
         G.Open (5);
      end Go;
   end Guard;

   type Rec (G : access Gate) is limited null record;

   procedure Open_It (G : access Gate) is
   begin
      G.Open (3);
   end Open_It;

   A : aliased Gate;
   R : Rec (A'Access);
   P : Guard (A'Access);
begin
   Open_It (A'Access);
   R.G.Open (4);
   P.Go;
   declare
      O : Opener (A'Access, 2);
   begin
      null;
   end;
end Access_Discriminants;
