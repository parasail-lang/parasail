with Host_IO;
package body Ada.Calendar.Time_Zones is

   function Local_Time_Offset (Date : Time := Clock) return Time_Offset is
      Result : constant Integer := Host_IO.UTC_Offset (Integer (Date));
   begin
      if Result = Host_IO.Unknown_Offset then
         raise Unknown_Zone_Error;
      end if;
      return Time_Offset (Result);
   end Local_Time_Offset;

end Ada.Calendar.Time_Zones;
