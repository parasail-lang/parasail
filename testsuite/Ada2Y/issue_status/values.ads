--  An aggregate aspect as in AI22-0134-1; found by the search for units
package Values is
   type Table is private with
     Aggregate => (Empty       => Empty_Table,
                   Add_Named   => Add_Pair,
                   Add_Unnamed => Add_Value);
   function Empty_Table return Table;
   procedure Add_Pair (T : in out Table; Key : String; Value : Integer);
   procedure Add_Value (T : in out Table; Value : Integer);
   function Sum (T : Table) return Integer;
private
   type Table is record
      Total : Integer := 0;
   end record;
   function Empty_Table return Table is (Total => 0);
   function Sum (T : Table) return Integer is (T.Total);
end Values;
