package body Tasks_In_Generic is
   Calls : Integer := 0;
   task Hidden is
      entry Bump;
   end Hidden;

   protected body Store is
      procedure Put (N : Integer) is
      begin
         Value := N;
         Is_Full := True;
      end Put;
      entry Get (N : out Integer) when Is_Full is
      begin
         N := Value;
         Is_Full := False;
      end Get;
   end Store;

   task body Stepper is
      Sum : Integer := 0;
   begin
      for I in 1 .. Count loop
         Sum := Sum + Step;
      end loop;
      select
         accept Total (N : out Integer) do
            Hidden.Bump;
            N := Sum;
         end Total;
      or
         terminate;
      end select;
   end Stepper;

   task body Hidden is
   begin
      loop
         select
            accept Bump do
               Calls := Calls + 1;
               Store.Put (Calls * Step);
            end Bump;
         or
            terminate;
         end select;
      end loop;
   end Hidden;
end Tasks_In_Generic;
