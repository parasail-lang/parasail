package Counters is
   type Change is access protected procedure (By : Integer := 1);
   type Reader is access protected function return Integer;

   protected type Counter (Start : Integer) is
      procedure Add (By : Integer);
      procedure Add_Get (N : in out Integer; Old : out Integer);
      function Value return Integer;
   private
      Sum : Integer := Start;
   end Counter;

   protected Total is
      procedure Add (By : Integer);
      function Value return Integer;
      function Scaled (N : Integer) return Integer;
   private
      Sum : Integer := 0;
   end Total;

   function Adder return Change is (Total.Add'Access);
end Counters;
