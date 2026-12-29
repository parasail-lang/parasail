package body Colors is
   function Code return Integer is
     (Color'Pos (K1.Copy) + 10 * Color'Pos (K2.Copy)
      + 100 * Light'Pos (K3.Copy) + 1000 * Color'Pos (K4.Copy)
      + 10_000 * Light'Pos (K5.Copy));
end Colors;
