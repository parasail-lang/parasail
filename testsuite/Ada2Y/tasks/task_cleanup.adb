with Ada.Finalization; with Ada.Text_IO; use Ada.Text_IO;
--  Objects are finalized when a task is aborted, when an exception leaves a
--  task body, an accept statement or a protected operation, and at normal
--  ends of these
procedure Task_Cleanup is
   package P is
      type T is new Ada.Finalization.Limited_Controlled with record
         N : Integer := 0;
      end record;
      procedure Initialize (X : in out T);
      procedure Finalize (X : in out T);
      Live : Integer := 0 with Atomic;
   end P;
   package body P is
      procedure Initialize (X : in out T) is
      begin
         Live := Live + 1;
      end Initialize;
      procedure Finalize (X : in out T) is
      begin
         Live := Live - 1;
      end Finalize;
   end P;
   Err : exception;

   procedure Show (S : String) is
   begin
      Put_Line (S & P.Live'Image);
   end Show;

   procedure Nest (N : Natural) is
      X : P.T;
   begin
      if N = 0 then
         delay 10.0;
      else
         Nest (N - 1);
      end if;
   end Nest;
begin
   Handler_Beside_Task :
   declare
      task T;
      task body T is
         X : P.T;
      begin
         begin
            raise Err;
         exception
            when Err => Put_Line ("handled in task");
         end;
      end T;
   begin
      begin
         raise Err;
      exception
         when Err => null;
      end;
   end Handler_Beside_Task;
   Show ("handler");

   Aborted_While_Nested :
   declare
      task T;
      task body T is
         X : P.T;
      begin
         Nest (3);
         Put_Line ("wrong");
      end T;
   begin
      delay 0.2;
      Show ("nested");
      abort T;
      while not T'Terminated loop
         delay 0.01;
      end loop;
      Show ("aborted");
   end Aborted_While_Nested;

   Exception_Ends_Task :
   declare
      task T;
      task body T is
         X, Y : P.T;
      begin
         raise Err;
      end T;
   begin
      null;
   end Exception_Ends_Task;
   Show ("task ended");

   Exception_In_Accept :
   declare
      task T is
         entry E (N : Integer);
      end T;
      task body T is
         X : P.T;
      begin
         for I in 1 .. 2 loop
            begin
               accept E (N : Integer) do
                  declare
                     Y : P.T;
                  begin
                     if N = 1 then
                        raise Err;
                     end if;
                     Show ("in accept");
                  end;
               end E;
            exception
               when Err =>
                  delay 0.1;  --  after the caller's message
                  Show ("in server");
            end;
         end loop;
      end T;
   begin
      begin
         T.E (1);
      exception
         when Err => Put_Line ("in caller");
      end;
      T.E (2);
   end Exception_In_Accept;
   Show ("accept");

   Exception_In_Protected :
   declare
      protected O is
         procedure Q (N : Integer);
         entry E (N : Integer);
      private
         Is_Open : Boolean := False;
      end O;
      protected body O is
         procedure Q (N : Integer) is
            X : P.T;
         begin
            Is_Open := True;
            if N = 1 then
               raise Err;
            end if;
            Show ("in Q");
         end Q;
         entry E (N : Integer) when Is_Open is
            X : P.T;
         begin
            if N = 1 then
               raise Err;
            end if;
            Show ("in E");
         end E;
      end O;
   begin
      for I in 1 .. 2 loop
         begin
            O.Q (I);
         exception
            when Err => Show ("Q");
         end;
         begin
            O.E (I);
         exception
            when Err => Show ("E");
         end;
      end loop;
   end Exception_In_Protected;
   Show ("end");
end Task_Cleanup;
