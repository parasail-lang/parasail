package States is
   protected Box is
      procedure Put (N : Integer);
      function Get return Integer;
      entry Never;
   private
      V : Integer := 0;
   end Box;
   task Endless;
   task Asker is
      entry Ask (N : out Integer);
   end Asker;
end States;
