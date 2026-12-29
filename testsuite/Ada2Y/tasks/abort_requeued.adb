--  Abort a task whose call has been requeued
with Ada.Text_IO; use Ada.Text_IO;
procedure Abort_Requeued is
   task Never_Accepts is
      entry Input;
      entry Stop;
   end Never_Accepts;
   task Forward is
      entry Input;
   end Forward;
   task type Caller;
   task body Caller is
   begin
      Forward.Input;
      Put_Line ("not reached");
   exception
      when others => Put_Line ("bad handler");
   end Caller;
   type Ptr is access Caller;
   task body Never_Accepts is
   begin
      accept Stop;
   end Never_Accepts;
   task body Forward is
   begin
      accept Input do requeue Never_Accepts.Input with abort; end Input;
   end Forward;
   C : Ptr := new Caller;
begin
   delay 0.2;
   Put_Line ("aborting");
   abort C.all;
   while not C.all'Terminated loop delay 0.01; end loop;
   Never_Accepts.Stop;
   Put_Line ("done");
end Abort_Requeued;
