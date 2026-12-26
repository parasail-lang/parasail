------------------------------------------------------------------------------
--                              P A R A S A I L                             --
--                                                                          --
--                     Copyright (C) 2012-2026, AdaCore                     --
--                                                                          --
-- This is free software;  you can redistribute it  and/or modify it  under --
-- terms of the  GNU General Public License as published  by the Free Soft- --
-- ware  Foundation;  either version 3,  or (at your option) any later ver- --
-- sion.  This software is distributed in the hope  that it will be useful, --
-- but WITHOUT ANY WARRANTY;  without even the implied warranty of MERCHAN- --
-- TABILITY or FITNESS FOR A PARTICULAR PURPOSE. See the GNU General Public --
-- License for  more details.  You should have  received  a copy of the GNU --
-- General  Public  License  distributed  with  this  software;   see  file --
-- COPYING3.  If not, go to http://www.gnu.org/licenses for a complete copy --
-- of the license.                                                          --
--                                                                          --
-- The ParaSail language and implementation were originally developed by    --
-- S. Tucker Taft.                                                          --
------------------------------------------------------------------------------

--  Table of the top-level library units (modules and stand-alone
--  operations) produced by the parser.
--  Parsing a file adds its units here, rather than straight to the library.
--  Before semantic analysis starts, the units that are needed are moved
--  into the library, in the order they were parsed.
--
--  Units from files named on the command line (including the standard
--  library) are always needed.  A unit from a file found by searching a
--  directory is needed only if a needed unit depends on it:
--   * it is named, or is an ancestor of a unit named, in an import
--     (or "with") clause of a needed unit;
--   * it is an ancestor of a needed unit;
--   * it has the same full name as a needed unit (an interface and its
--     class, or a package spec and its body);
--   * for ParaSail, Parython and Javallel only, its simple name appears
--     as an identifier anywhere in a needed unit, and that unit could see
--     it given its import clauses.  (The Ada-like languages require a
--     context clause for every library unit used.)
--  When several units have the same full name, units from files named on
--  the command line hide those found by search, and units in an earlier
--  search directory hide those in a later one.

with Ada.Containers.Indefinite_Vectors;

package PSC.Trees.Semantics.Library_Units is

   type Unit_Origin is
     (Explicit_File,     --  A file named on the command line
      Search_File);      --  A file found by searching a directory

   procedure Set_Origin
     (Origin : Unit_Origin;
      File : String := "";
      Dir_Index : Natural := 0;
      Is_Standard_Library : Boolean := False;
      Is_Strict_Ada : Boolean := False);
   --  Set the origin recorded for units added from now on, until the next
   --  call.  Called by the driver before it parses each file.
   --  File is the name of the file about to be parsed.  Dir_Index is the
   --  position of its directory in the search order (0 for an explicit
   --  file).  Is_Standard_Library is True for the standard library, whose
   --  identifiers never cause a searched unit to be needed.
   --  Is_Strict_Ada is True if the file is in strict Ada, where a context
   --  clause applies also to the body and the children of the unit.
   --  This also starts recording the identifiers in each unit.

   procedure Add_Unit (Unit : Optional_Tree; Is_Interface_Like : Boolean);
   --  Add a top-level module or operation to the table.
   --  Is_Interface_Like is True for a module interface or an operation
   --  declaration (as opposed to a body or an operation definition).

   procedure Compute_Needed_Units
     (Unresolved_Imports : out Boolean;
      Search_Might_Help : out Boolean);
   --  Work out which units are needed, starting from the units in explicit
   --  files, using the rules above.  This may be called again after more
   --  files are parsed; it starts afresh each time.
   --  Unresolved_Imports is set True if an import (or "with") clause of
   --  a needed unit covers no unit at all.
   --  Search_Might_Help is set True if Unresolved_Imports is True, or if
   --  some needed unit (other than in the standard library) is in a
   --  language where a unit can be used without naming it in an import
   --  clause, so that parsing more files might find more needed units.

   package String_Vectors is
     new Ada.Containers.Indefinite_Vectors (Positive, String);

   Search_Directories : String_Vectors.Vector;
   --  The directories that were searched, set by the driver.  They are used
   --  to suggest a name for a unit that was not found.

   function File_Names_Needed return String_Vectors.Vector;
   --  Return, for each needed strict Ada unit, for each unit named in its
   --  context clause, and for the ancestors of these, the name without a
   --  suffix of the file expected to hold it, for example "ada-text_io".
   --  Call after Compute_Needed_Units.

   function Is_Defined (File_Name : String) return Boolean;
   --  Return True if there is a unit (a declaration or a body) with the
   --  name that corresponds to File_Name, as in File_Names_Needed

   procedure Report_Ambiguous_Units (Num_Errors : out Natural);
   --  Report an error for each needed module (interface or body) that is
   --  defined in two files of the same search directory, and return the
   --  number of errors.  Call after the last Compute_Needed_Units.

   function File_Is_Needed (File : String) return Boolean;
   --  Return True if some needed unit came from the given file

   function Name_Is_Used (Name : String) return Boolean;
   --  Return True if Name appears, ignoring case, as an identifier in
   --  some needed unit other than one in the standard library.
   --  Used to decide whether a searched file whose syntax errors kept it
   --  from defining any needed unit might have been meant to define one.

   Is_Unit_Missing : Boolean := False;
   --  Set True by Take_Needed_Units if a unit named in a context clause of a
   --  strict Ada unit does not exist

   procedure Take_Needed_Units (Interfaces, Bodies : in out Lists.List);
   --  Append each needed unit not already taken to Interfaces or to Bodies,
   --  according to whether it is interface-like, in the order the units
   --  were added except that a unit follows its ancestors, and mark it as
   --  taken.  Add to the import clauses of a strict Ada unit those that it
   --  inherits.
   --  This also stops recording identifiers.

   function Main_Procedure (File : String) return String;
   --  Return the name of the last library-level procedure without
   --  parameters defined in the given file, or "" if there is none

end PSC.Trees.Semantics.Library_Units;
