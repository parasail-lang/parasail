--  Endless recursion in a program with a task.  The block with the handler
--  is then executed by the main thread, which has a smaller stack.
with Ada.Text_IO; use Ada.Text_IO;
procedure Overflow_With_Task is
   task Helper is
      entry Stop;
   end Helper;
   task body Helper is
   begin
      accept Stop;
   end Helper;

   Depth : Natural := 0;

   function Count (N : Natural) return Natural is
   begin
      Depth := N;
      return 1 + Count (N + 1);
   end Count;
begin
   for I in 1 .. 2 loop
      begin
         Put_Line (Count (0)'Image);
      exception
         when Storage_Error =>
            Put_Line ("Storage_Error " & Boolean'Image (Depth > 100));
      end;
   end loop;
   Helper.Stop;
   Put_Line ("done");
end Overflow_With_Task;
