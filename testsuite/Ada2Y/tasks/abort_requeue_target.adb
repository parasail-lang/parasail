--  Abort a task that executes a nested accept statement for a requeued call
with Ada.Text_IO; use Ada.Text_IO;
procedure Abort_Requeue_Target is
   In_Accept : Boolean := False with Volatile;
   task Caller is entry Start; end Caller;
   task Middle is
      entry Input;
      entry Finish;
   end Middle;
   task Receiver is
      entry Input;
      entry Never;
   end Receiver;
   task body Caller is
   begin
      accept Start;
      Middle.Input;
      Put_Line ("wrong");
   exception
      when Tasking_Error => Put_Line ("Tasking_Error");
      when others => Put_Line ("others in Caller");
   end Caller;
   task body Middle is
   begin
      accept Input do
         requeue Receiver.Input with abort;
      end Input;
      accept Finish;
      Put_Line ("Finish");
   exception
      when others => Put_Line ("others in Middle");
   end Middle;
   task body Receiver is
   begin
      accept Input do
         In_Accept := True;
         accept Never;
      end Input;
   exception
      when others => Put_Line ("others in Receiver");
   end Receiver;
begin
   Caller.Start;
   while not In_Accept loop delay 0.01; end loop;
   abort Receiver;
   while not (Caller'Terminated and Receiver'Terminated) loop delay 0.01; end loop;
   Middle.Finish;
   while not Middle'Terminated loop delay 0.01; end loop;
   Put_Line ("done");
end Abort_Requeue_Target;
