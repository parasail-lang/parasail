--  Ada.Exceptions (RM 11.4.1)
--
--  An exception is a type and an occurrence is an object of it, so an
--  occurrence also serves as the identity of its exception.

package Ada.Exceptions
  with Nonblocking, Global => in out synchronized
is
   pragma Preelaborate;

   subtype Exception_Occurrence is
     A2X.Core.Exception_Type.Exception_Type'Class;
   subtype Exception_Id is Exception_Occurrence;

   Null_Exception : exception;
   Null_Id : constant Exception_Id := Null_Exception'Identity;
   Null_Occurrence : constant Exception_Occurrence := Null_Exception'Identity;

   --  "=" for Exception_Id is defined with Exception_Type

   --  These also take an Exception_Id:
   function Exception_Name (X : Exception_Occurrence) return String;
   function Exception_Message (X : Exception_Occurrence) return String;
   function Exception_Information (X : Exception_Occurrence) return String;
   function Exception_Identity (X : Exception_Occurrence) return Exception_Id;

   procedure Raise_Exception
     (E : in Exception_Id; Message : in String := "");
   procedure Reraise_Occurrence (X : in Exception_Occurrence);

   procedure Save_Occurrence
     (Target : out Exception_Occurrence;
      Source : in Exception_Occurrence);

end Ada.Exceptions;
