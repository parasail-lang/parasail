package body Counters is
   protected body Counter is
      procedure Add (By : Integer) is
      begin
         Sum := Sum + By;
      end Add;

      procedure Add_Get (N : in out Integer; Old : out Integer) is
      begin
         Old := Sum;
         Sum := Sum + N;
         N := Sum;
      end Add_Get;

      function Value return Integer is (Sum);
   end Counter;

   protected body Total is
      procedure Add (By : Integer) is
      begin
         Sum := Sum + By;
      end Add;

      function Value return Integer is (Sum);
      function Scaled (N : Integer) return Integer is (N * Sum);
   end Total;
end Counters;
