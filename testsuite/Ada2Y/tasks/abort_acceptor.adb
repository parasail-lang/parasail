--  Abort a task during a rendezvous
with Ada.Text_IO; use Ada.Text_IO;
procedure Abort_Acceptor is
   task Receiver is
      entry Input;
      entry Never;
   end Receiver;
   task Caller;
   task body Caller is
   begin
      Receiver.Input;
      Put_Line ("not reached");
   exception
      when Tasking_Error => Put_Line ("Tasking_Error");
   end Caller;
   task body Receiver is
   begin
      accept Input do
         Put_Line ("in accept");
         accept Never;
      end Input;
   exception
      when others => Put_Line ("bad handler");
   end Receiver;
begin
   delay 0.2;
   abort Receiver;
   while not (Caller'Terminated and Receiver'Terminated) loop delay 0.01; end loop;
   Put_Line ("done");
end Abort_Acceptor;
