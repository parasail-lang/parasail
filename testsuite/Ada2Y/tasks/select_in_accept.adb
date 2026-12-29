--  An asynchronous select statement within an accept body
with Ada.Text_IO; use Ada.Text_IO;
procedure Select_In_Accept is
   Canceled : exception;
   Count : Integer := 0;
   task type TC is
      entry Calc (Limit : in Duration);
   end TC;
   task body TC is
   begin
      loop
         select
            accept Calc (Limit : in Duration) do
               select
                  delay Limit;
                  Put_Line ("trigger");
                  raise Canceled;
               then abort
                  loop Count := Count + 1; delay 0.001; end loop;
                  Put_Line ("not aborted");
               end select;
               Put_Line ("after select");
            exception
               when Canceled => Put_Line ("canceled");
            end Calc;
         or terminate;
         end select;
      end loop;
   end TC;
begin
   declare
      T : TC;
   begin
      T.Calc (0.1);
   end;
   Put_Line (Boolean'Image (Count > 0));
end Select_In_Accept;
