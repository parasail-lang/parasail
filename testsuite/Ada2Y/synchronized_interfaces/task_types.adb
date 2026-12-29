--  Task types with progenitors, RM 9.1 (9.2/3)
with Ada.Text_IO; use Ada.Text_IO;
procedure Task_Types is

   package Services is
      type Service is task interface;
      procedure Start (S : Service) is abstract;
      procedure Get (S : in out Service; X : out Integer) is abstract;
      procedure Finish (S : in out Service) is abstract;

      type Counting is task interface and Service;

      task type Counter (Step : Integer) is new Counting with
         entry Start;
         entry Get (X : out Integer);
         entry Finish;
      end Counter;
   end Services;
   package body Services is
      task body Counter is
         N : Integer := 0;
      begin
         accept Start;
         loop
            select
               accept Get (X : out Integer) do
                  N := N + Step;
                  X := N;
               end Get;
            or
               accept Finish;
               Put_Line ("finished" & N'Image);
               exit;
            end select;
         end loop;
      end Counter;
   end Services;
   use Services;

   procedure Use_Service (S : access Service'Class) is
      X : Integer;
   begin
      Start (S.all);
      S.Get (X);
      Put (X'Image);
      S.Get (X => X);
      Put_Line (X'Image);
   end Use_Service;

   Ptr : access Counting'Class;
begin
   Ptr := new Counter (3);
   Use_Service (Ptr);
   Finish (Ptr.all);
   delay 0.05;
   Ptr := new Counter (-1);
   Use_Service (Ptr);
   Finish (Ptr.all);
   delay 0.05;
end Task_Types;
