--  Ada.Calendar.Time_Zones (RM 9.6.1)

package Ada.Calendar.Time_Zones
  with Nonblocking, Global => in out synchronized
is

   type Time_Offset is range -28 * 60 .. 28 * 60;

   Unknown_Zone_Error : exception;

   function Local_Time_Offset (Date : Time := Clock) return Time_Offset;
   function UTC_Time_Offset (Date : Time := Clock) return Time_Offset
     renames Local_Time_Offset;

end Ada.Calendar.Time_Zones;
