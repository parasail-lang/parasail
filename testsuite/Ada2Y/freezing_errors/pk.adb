package body Pk is
   package body Inner is
      function F return Priv is (Cc);
   end Inner;
   package body G is
      function Both return Integer is (10 * Priv'Pos (Inp) + N);
   end G;
   function Hidden (P : Priv) return Integer is (Priv'Pos (P));
   function Next (P : Priv := DC; N : Integer := Size) return Priv is
     (Priv'Val ((Priv'Pos (P) + N) mod 3));
   function Make return Two is ((D => 2, C => DC));
   procedure Set (X : in out Priv) is
   begin
      X := Late;
   end Set;
   function Pos (X : Priv := DC) return Integer is
     (Hidden (X) + 10 * Whole (2).N + 100 * Total + Priv'Pos (Early));
end Pk;
