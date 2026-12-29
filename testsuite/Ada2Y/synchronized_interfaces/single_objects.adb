--  A single task and a single protected object with progenitors
with Ada.Text_IO; use Ada.Text_IO;
procedure Single_Objects is

   package Services is
      type Service is task interface;
      procedure Start (S : Service) is abstract;
      procedure Get (S : in out Service; X : out Integer) is abstract;
      procedure Finish (S : in out Service) is abstract;
   end Services;
   use Services;

   package Signals is
      type Signal is protected interface;
      procedure Send (S : in out Signal) is abstract;
      procedure Await (S : in out Signal) is abstract;
   end Signals;
   use Signals;

   protected Event is new Signal with
      procedure Send;
      entry Await;
   private
      Is_Set : Boolean := False;
   end Event;
   protected body Event is
      procedure Send is
      begin
         Is_Set := True;
      end Send;
      entry Await when Is_Set is
      begin
         Is_Set := False;
      end Await;
   end Event;

   task Waiter is new Service with
      entry Start;
      entry Get (X : out Integer);
      entry Finish;
   end Waiter;
   task body Waiter is
   begin
      accept Start;
      Event.Await;
      Put_Line ("waiter: event");
      accept Get (X : out Integer) do X := 99; end Get;
      accept Finish;
      Put_Line ("waiter: finished");
   end Waiter;

   procedure Send_To (S : in out Signal'Class) is
   begin
      S.Send;
   end Send_To;

   A : Integer;
begin
   Waiter.Start;
   Send_To (Event);
   Waiter.Get (A);
   Put_Line ("got" & A'Image);
   Waiter.Finish;
end Single_Objects;
