pragma Restrictions (No_Unrecognized_Aspects);
procedure Restricted is
   X : Integer := 1 with Volatyle;   --  An error
   Y : Integer := 1 with Volatile;
begin
   Y := X;
end Restricted;
