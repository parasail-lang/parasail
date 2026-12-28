with Ada.Text_IO; use Ada.Text_IO;
with Shared; use Shared;
with Workers; use Workers;
procedure In_Packages is
   protected Local is
      procedure Set;
      function Get return Boolean;
   private
      Flag : Boolean := False;
   end Local;
   protected body Local is
      procedure Set is begin Flag := True; end Set;
      function Get return Boolean is (Flag);
   end Local;
   X : Integer;
begin
   Local.Set;
   Counter.Wait_For_Ten;
   while Counter.Value < 131 loop delay 0.01; end loop;
   Put_Line ("counter" & Integer'Image (Counter.Value));
   First.Pass;
   select
      Second.Pass;
      Put_Line ("wrong: passed");
   else
      Put_Line ("second is closed");
   end select;
   Second.Open;
   Second.Pass;
   Both.Left.Open;
   Both.Left.Pass;
   Both.Right.Pass;
   for S of All_Slots loop
      S.Lock.Pass;
      Put_Line ("slot" & S.Num'Image);
   end loop;
   Adder.Start (3);
   Adder.Start (4);
   Adder.Result (X);
   Put_Line ("sum" & X'Image);
   for I in Echoes'Range loop
      Echoes (I).Put (I * 10);
   end loop;
   for I in Echoes'Range loop
      Echoes (I).Get (X);
      Put_Line ("echo" & X'Image);
   end loop;
   Put_Line (Boolean'Image (One'Terminated) & " " & Boolean'Image (Adder'Callable));
end In_Packages;
