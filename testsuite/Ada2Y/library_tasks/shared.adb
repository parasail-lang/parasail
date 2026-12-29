package body Shared is
   protected body Counter is
      procedure Add (N : Integer) is
      begin
         Total := Total + N;
      end Add;
      function Value return Integer is (Total);
      entry Wait_For_Ten when Total >= 10 is
      begin
         Total := Total + 100;
      end Wait_For_Ten;
   end Counter;

   protected body Gate is
      entry Pass when Opened is
      begin
         null;
      end Pass;
      procedure Open is
      begin
         Opened := True;
      end Open;
      function Is_Open return Boolean is (Opened);
   end Gate;
end Shared;
