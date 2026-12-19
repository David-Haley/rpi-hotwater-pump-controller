-- This package provides for periodic operation of the boost element for the
-- purposes of sanitising (killing Leagionella) and for comfort.
-- Author    : David Haley
-- Created   : 04/04/2019
-- Last Edit : 20/12/2026

--  20261220 : "Boost off at startup" event added.
--  20261219 : Reliability changes. Boost time expiry sets Boost_Failure and no
--  longer terminates the task; exceptions in the loop are handled per
--  iteration. Requested and acknowledged boost states tracked separately,
--  unacknowledged requests are retried each minute. Boost state read at
--  startup. Startup delay moved out of Start_Boost and can be interrupted by
--  Stop_Boost. Exception handling reviewed: Calculate_Next_Run_Time no longer
--  raises Constraint_Error in the last 30 s of a month, Start_Boost and
--  startup handle exceptions, repeated loop errors logged once, file closed
--  if Update_Next_Boost_Time fails, partly corrupt boost files rejected,
--  leap second not passed to Time_Of.
--  20260619 : Compiler warnings removed
-- 20250502 : Controller_State prefix removed from all Global_Data references.
-- 20230916 : Boost task renamed to Boost_Task to avoid conflict with package
-- name. Boost start delayed to allow home automation to start first.
-- 20220820 :  Events_and_Errors move to DJH.Events_and_Errors.
-- 20220729 : Comfortable temperature reached event added and reset event
-- wording changed.
-- 20220723 : Event added for comfort reset.
-- 20220719 : Correction to test that calls Clear_Is_Comfortable, including
-- Time_Zone so local time rather than UTC is used.
-- 20220715 : Indirect call to Boost entries converted to renames and _SV
-- removed from Controller_State entries.
-- 20220714 : Clear_Is_Comfortable is now called at Comfort_Hour.
-- 20220607 : Correction to safety turn off.
-- 20220531 : On start up update boost time if it is in the past 
-- 20220523 : Automatic Boost for comfort added.
-- 20210722 : Manual Boost facility added.
-- 20210306 : Start_Boost added
-- 20210303 : Unified version of date and time strings used.
-- 20210220 : Now uses Events and Errors
-- 20190416 : Boost production build without debug code.
-- 20190408 : sense of comparison between clock and Next_Boost_Time_SV
-- corrected. Found by inspection, debug code retained.
-- 20190407 : Debug code inserted

with Ada.Text_IO; use Ada.Text_IO;
with Ada.Calendar.Arithmetic; use Ada.Calendar.Arithmetic;
with Ada.Calendar.Time_Zones; use Ada.Calendar.Time_Zones;
with Ada.Calendar.Formatting; use Ada.Calendar.Formatting;
with Ada.Directories; use Ada.Directories;
with DJH.Events_and_Errors; use DJH.Events_and_Errors;
with Pump_Controller_Types; use Pump_Controller_Types;
with Configuration; use Configuration;
with Global_Data; use Global_Data;
with Home_Automation; use Home_Automation;

package body Boost is

   Next_Boost_File_Name : constant String := "Next_Boost.";
   Current_Extension : constant String := "txt";
   Backup_Extension : constant String := "bak";
   Temporary_Extension : constant String := "tmp";
   Run_Interval : constant Duration := 60.0;

   function Next_Boost_Time (T : in Time) return Time is
   
      -- returns a time where the hour is the Sanitise_Hour as specified in the
      -- configuration file. This time can be in the past if the hour in T is
      -- greater than the hour the Sanitise_Hour.

      Year : Year_Number;
      Month : Month_Number;
      Day : Day_Number;
      This_Hour : Hour_Number;
      Minute : Minute_Number;
      Second : Second_Number;
      Sub_Second : Second_Duration;
      Leap_Second : Boolean;

   begin -- Next_Boost_Time
      Split (T, Year, Month, Day,
             This_Hour, Minute, Second, Sub_Second,
             Leap_Second, UTC_Time_Offset (T));
      --  Leap_Second is not passed on, Time_Of raises Time_Error for a leap
      --  second other than at 23:59:59.
      return Time_Of (Year, Month, Day, Boost_Hour, 0, 0, 0.0, False,
                      UTC_Time_Offset (T));
   end Next_Boost_Time;

   procedure Read_Next_Boost_Time (Boost_Time : out Boost_Times) is
   
      -- This procedure reads the next boost time file if it exists. If
      -- the file does not exist or contains a bad value it attempts to read the
      -- backup file. If the backup cannot be read or contains a bad value then
      -- new files are created containing a suitable time which is returned; If
      -- either the current file or the backup is read successfully the result
      -- of the read is returned.

      Boost_File : File_Type;
      Success : Boolean := True;
      Next_Read, Mandatory_Read : Time;
      --  Both values are read before either is used, so a partly corrupt
      --  file does not alter the result.

   begin -- Read_Next_Boost_Time
      begin -- read current file
         Open (Boost_File, In_File,
               Next_Boost_File_Name & Current_Extension);
         Next_Read := Value (Get_Line (Boost_File));
         Mandatory_Read := Value (Get_Line (Boost_File));
         Close (Boost_File);
         Boost_Time := (Next_Boost_Time => Next_Read,
                        Mandatory_Boost_Time => Mandatory_Read);
      exception
         when Event: others =>
            -- do nothing and drop through to read backup file
            Put_Error ("Reading next boost primary", Event);
            if Is_Open (Boost_File) then
               Close (Boost_File);
            end if; --  Is_Open (Boost_File)
            Success := False;
      end; -- read current file
      if not Success then
         Success := True;
         begin -- read backup file
            Open (Boost_File, In_File,
                  Next_Boost_File_Name & Backup_Extension);
            Next_Read := Value (Get_Line (Boost_File));
            Mandatory_Read := Value (Get_Line (Boost_File));
            Close (Boost_File);
            Boost_Time := (Next_Boost_Time => Next_Read,
                           Mandatory_Boost_Time => Mandatory_Read);
            -- Create a matching current file, this allows the update process to
            -- proceed normally
            Create (Boost_File, Out_File,
                    Next_Boost_File_Name & Current_Extension);
            Put_Line (Boost_File, Image (Boost_Time.Next_Boost_Time));
            Put_Line (Boost_File, Image (Boost_Time.Mandatory_Boost_Time));
            Close (Boost_File);
         exception
            when Event : others =>
               -- do nothing and drop through to create new files
               Put_Error ("Reading next boost backup", Event);
               if Is_Open (Boost_File) then
                  Close (Boost_File);
               end if; --  Is_Open (Boost_File)
               Success := False;
         end; -- read backup file
      end if; -- Success
      if not Success then
         -- if execution reaches this code the initial value of Next and
         -- Mandatory will be returned. This will be the case even if an
         -- exception is raised when attempting to create new files;
         Boost_Time.Next_Boost_Time := Next_Boost_Time (Clock);
         Boost_Time.Mandatory_Boost_Time := Boost_Time.Next_Boost_Time;
         begin -- Creat new files
            Put_Event ("Next Boost files not found, time set to: " &
                         Image (Boost_Time.Next_Boost_Time, False,
                         UTC_Time_Offset));
            Create (Boost_File, Out_File, Next_Boost_File_Name &
                      Backup_Extension);
            Put_Line (Boost_File, Image (Boost_Time.Next_Boost_Time));
            Put_Line (Boost_File, Image (Boost_Time.Mandatory_Boost_Time));
            Close (Boost_File);
            Create (Boost_File, Out_File, Next_Boost_File_Name &
                      Current_Extension);
            Put_Line (Boost_File, Image (Boost_Time.Next_Boost_Time));
            Put_Line (Boost_File, Image (Boost_Time.Mandatory_Boost_Time));
            Close (Boost_File);
         exception
            when Event : others =>
               Set_Fault (Boost_Failure);
               Put_Error ("Creating next boost", Event);
               if Is_Open (Boost_File) then
                  Close (Boost_File);
               end if; --  Is_Open (Boost_File)
         end; -- Create new files
      end if; -- not Success
   end Read_Next_Boost_Time;

   procedure Update_Next_Boost_Time is
   
      -- This procedure updated the file next boost time stored in the filing
      -- system. It attempts to maintain two copies of the file, that is, a
      -- current file and a backup file. When a new value is to be written a
      -- a temporary file is creared, the old backup deleted then a sequence of
      -- renames to maintain the current and backup file names.

      Boost_File : File_Type;
      Boost_Time : Boost_Times;

   begin -- Update_Next_Boost_Time
      Boost_Time := Next_Boost;
      Create (Boost_File, Out_File,
              Next_Boost_File_Name & Temporary_Extension);
      Put_Line (Boost_File, Image (Boost_Time.Next_Boost_Time));
      Put_Line (Boost_File, Image (Boost_Time.Mandatory_Boost_Time));
      Close (Boost_File);
      if Exists (Next_Boost_File_Name & Backup_Extension) and then
        Exists (Next_Boost_File_Name & Current_Extension) then
         -- Only delete backup if there is also a current file
         Delete_File (Next_Boost_File_Name & Backup_Extension);
         Rename (Next_Boost_File_Name & Current_Extension,
                 Next_Boost_File_Name & Backup_Extension);
      elsif Exists (Next_Boost_File_Name & Current_Extension) then
         -- There is no backup proceed to rename current file
         Rename (Next_Boost_File_Name & Current_Extension,
                 Next_Boost_File_Name & Backup_Extension);
      end if; -- tests on current and backup file existance
      Rename (Next_Boost_File_Name & Temporary_Extension,
              Next_Boost_File_Name & Current_Extension);
   exception
      when Event : others =>
         Set_Fault (Boost_Failure);
         Put_Error ("Update next boost",  Event);
         if Is_Open (Boost_File) then
            Close (Boost_File);
         end if; --  Is_Open (Boost_File)
   end Update_Next_Boost_Time;

   function Calculate_Next_Run_Time return Time is
      --  Returns the start of the next Run_Interval (minute) boundary, strictly
      --  after the current time. Arithmetic is on Time, so day, month and year
      --  boundaries need no special treatment. The offset into the interval is
      --  derived from the local time of day which is unaffected by daylight
      --  saving changes because they are whole hours.

      Interval_Seconds : constant Positive := Positive (Run_Interval);
      This_Time : constant Time := Clock;
      Day_Seconds : constant Day_Duration := Ada.Calendar.Seconds (This_Time);
      Whole_Seconds : Natural := Natural (Day_Seconds);
      Into_Interval : Duration;

   begin -- Calculate_Next_Run_Time
      if Duration (Whole_Seconds) > Day_Seconds then
         -- Natural rounds to nearest, truncation required
         Whole_Seconds := Whole_Seconds - 1;
      end if; -- Duration (Whole_Seconds) > Day_Seconds
      Into_Interval := Day_Seconds -
        Duration ((Whole_Seconds / Interval_Seconds) * Interval_Seconds);
      return This_Time + (Run_Interval - Into_Interval);
   end Calculate_Next_Run_Time;

   task body Boost_Task is

      type Boost_States is (Boost_Off, Boost_On, Boost_Unknown);

      Safe_Count : constant Natural := 10;
      -- after Safe_Count consecutive sufficiently high temperature readings the
      -- temperature can be considered safe.
      Boost_Limit : constant Natural := 10 * 60; -- 10 hours
      -- After Boost_Limit minutes the boost is turned off and an an alarm
      -- raised if the required temperature has not been reached.
      Run_Boost : Boolean := True;
      Next_Time : Time := Calculate_Next_Run_Time;
      Time_Zone : Time_Zones.Time_Offset := UTC_Time_Offset;
      Previous_Hour : Hour_Number := Hour (Next_Time, Time_Zone);
      Boost_Time, Previous_Boost_Time : Boost_Times;
      Over_Comfort_Count, Over_Safe_Count : Natural := 0;
      Boost_Requested, Is_Sanitise : Boolean := False;
      -- Boost_Requested is the state the controller wants the element to be in
      Boost_Confirmed : Boost_States := Boost_Unknown;
      -- The state last acknowledged by the home automation
      Request_Failure_Logged : Boolean := False;
      Remaining_Minutes : Natural := Boost_Limit;
      Startup_Is_On : Boolean;
      Loop_Error_Count : Natural := 0;

      procedure Synchronise is
         -- Sends a request if the requested state has not been acknowledged.
         -- Called at most once per loop iteration because each request may
         -- block for up to 59 s waiting for acknowledgement.

         Requested_State : constant Boost_States :=
           (if Boost_Requested then Boost_On else Boost_Off);
         Acknowledged : Boolean;

      begin -- Synchronise
         if Boost_Confirmed /= Requested_State then
            if Boost_Requested then
               Acknowledged := Request_Boost_On;
            else
               Acknowledged := Request_Boost_Off;
            end if; -- Boost_Requested
            if Acknowledged then
               Boost_Confirmed := Requested_State;
               if Request_Failure_Logged then
                  Put_Event ("Boost request acknowledged after retry, boost " &
                               (if Boost_Requested then "on" else "off"));
                  Request_Failure_Logged := False;
               end if; -- Request_Failure_Logged
            else
               -- The request may have been actioned even though it was not
               -- acknowledged.
               Boost_Confirmed := Boost_Unknown;
               if not Request_Failure_Logged then
                  Put_Event ("Boost " &
                               (if Boost_Requested then "on" else "off") &
                               " request not acknowledged, retrying");
                  Request_Failure_Logged := True;
               end if; -- not Request_Failure_Logged
            end if; -- Acknowledged
         end if; -- Boost_Confirmed /= Requested_State
      end Synchronise;

   begin -- Boost
      accept Start_Boost do
         begin -- Start_Boost exception block
            Read_Next_Boost_Time (Boost_Time);
         exception
            when Event : others =>
               --  Handled here so that the exception is not propagated to the
               --  caller or terminate the task. Boosting now errs on the side
               --  of safety.
               Set_Fault (Boost_Failure);
               Put_Error ("Start_Boost", Event);
               Boost_Time := (Next_Boost_Time => Clock,
                              Mandatory_Boost_Time => Clock);
         end; -- Start_Boost exception block
         Write_Next_Boost_Time (Boost_Time);
         Previous_Boost_Time := Boost_Time;
      end; -- Start_Boost
      select
         accept Stop_Boost do
            Run_Boost := False;
         end; -- Stop_Boost
      or
         delay 120.0; -- Allow time for Home automation to start
      end select;
      if Run_Boost then
         begin -- Startup exception block
            Put_Event ("Boost task starting");
            if Boost_Time.Mandatory_Boost_Time < Next_Boost_Time (Clock) then
               Boost_Time.Next_Boost_Time := Next_Boost_Time (Clock);
               Boost_Time.Mandatory_Boost_Time := Boost_Time.Next_Boost_Time;
               Write_Next_Boost_Time (Boost_Time);
               Put_Event ("Boost time corrected, was in past");
            end if; -- Boost_Time.Mandatory_Boost_Time < Next_Boost_Time (Clock)
            if Boost_State (Startup_Is_On) then
               Boost_Requested := Startup_Is_On;
               if Startup_Is_On then
                  Boost_Confirmed := Boost_On;
                  Is_Sanitise := Boost_Time.Next_Boost_Time <= Clock;
                  Remaining_Minutes := Boost_Limit;
                  Put_Event ("Boost on at startup, resumed");
               else
                  Boost_Confirmed := Boost_Off;
                  Put_Event ("Boost off at startup");
               end if; -- Startup_Is_On
            else
               Boost_Requested := False;
               Boost_Confirmed := Boost_Unknown;
               Put_Event ("Boost state unknown at startup, requesting off");
            end if; -- Boost_State (Startup_Is_On)
         exception
            when Event : others =>
               Set_Fault (Boost_Failure);
               Put_Error ("Boost task startup", Event);
               Boost_Requested := False;
               Boost_Confirmed := Boost_Unknown;
         end; -- Startup exception block
      end if; -- Run_Boost
      while Run_Boost loop
         select
            accept Stop_Boost do
               Run_Boost := False;
            end; -- Stop_Boost
         or
            delay until Next_Time;
            begin -- Boost loop exception block
               if Clock - Next_Time > 2.0 * Run_Interval then
                  -- prevents loop running multiple times in quick sccession
                  -- if there is a substantial step in time.
                  Next_Time := Calculate_Next_Run_Time;
               else
                  Next_Time := Next_Time + Run_Interval;
               end if; -- Clock - Next_Time > 2.0 * Run_interval
               Time_Zone := UTC_Time_Offset;
               Boost_Time := Next_Boost;
               -- Read state variable, may be changed by user interface
               if Tank_Temperature >= Comfort_Temperature then
                  Over_Comfort_Count := Over_Comfort_Count + 1;
                  if Tank_Temperature >= Sanitise_Temperature then
                     Over_Safe_Count := Over_Safe_Count + 1;
                  else
                     Over_Safe_Count := 0;
                  end if; -- Tank_Temperature >= ...
               else
                  Over_Comfort_Count := 0;
                  Over_Safe_Count := 0;
               end if; -- Tank_Temperature ...
               if Over_Comfort_Count >= Safe_Count then
                  if not Is_Comfortable then
                     if not Boost_Requested then
                        Put_Event ("Comfort temperature reached");
                     end if; -- not Boost_Requested
                     Set_Is_Comfortable;
                  end if; -- not Is_Comfortable
                  if Boost_Requested and not Is_Sanitise then
                     Boost_Requested := False;
                     Put_Event
                       ("Request Boost off (comfort temperature reached)");
                  end if; -- Boost_Requested and not Is_Sanitise
               end if; -- Over_Comfort_Count >= Safe_Count
               if Over_Safe_Count >= Safe_Count then
                  -- wait for Safe_Count readings (minutes) before increasing
                  -- next boost time
                  Boost_Time.Next_Boost_Time :=
                    Next_Boost_Time (Clock) + Day_Count (Sanitise_Day);
                  Boost_Time.Mandatory_Boost_Time :=
                    Boost_Time.Next_Boost_Time;
                  Write_Next_Boost_Time (Boost_Time);
                  -- This may occur many times but because effectively only the
                  -- day can be incremented the stored value will typically
                  -- only change once in a day
                  if Boost_Requested then
                     Boost_Requested := False;
                     Is_Sanitise := False;
                     Put_Event ("Request Boost off (safe temperature reached)");
                  end if; -- Boost_Requested
               end if; -- Over_Safe_Count >= Safe_Count
               if Next_Boost /= Previous_Boost_Time then
                  -- This should happen at most once per day or if a manual
                  -- boost is requestes so it will not wear out the SD card
                  Update_Next_Boost_Time; -- updates file
                  if Boost_Time.Next_Boost_Time =
                    Boost_Time.Mandatory_Boost_Time
                  then
                     Put_Event ("Automatic Boost Time update " &
                                  Image (Boost_Time.Next_Boost_Time, False,
                                  UTC_Time_Offset));
                  else
                     Put_Event ("Manual Boost Time Update " &
                                  Image (Boost_Time.Next_Boost_Time, False,
                                  UTC_Time_Offset));
                  end if; -- Boost_Time.Next_Boost_Time = ...
                  Previous_Boost_Time := Next_Boost;
               end if; -- Next_Boost /= Previous_Boost_Time
               if Hour (Boost_Time.Next_Boost_Time) = Hour (Clock) and
                 Boost_Time.Next_Boost_Time <= Clock and not Boost_Requested
               then
                  -- Initiate sanitie boost, terminated at Sanitise_Temperature
                  Boost_Requested := True;
                  Is_Sanitise := True;
                  Remaining_Minutes := Boost_Limit;
                  if Boost_Time.Next_Boost_Time =
                    Boost_Time.Mandatory_Boost_Time
                  then
                     Put_Event ("Automatic safety Request Boost On");
                  else
                     Put_Event ("Manual Request Boost On");
                  end if; -- Boost_Time.Next_Boost_Time = ...
               elsif Hour (Boost_Time.Next_Boost_Time) = Hour (Clock) and
                 not Is_Comfortable and not Boost_Requested
               then
                  -- Initiate comfort, terminates at Comfort_Temperature
                  Boost_Requested := True;
                  Remaining_Minutes := Boost_Limit;
                  Put_Event ("Automatic comfort Request Boost On");
               elsif Boost_Requested then
                  if Remaining_Minutes > 0 then
                     Remaining_Minutes := Remaining_Minutes - 1;
                  else
                     -- The task continues, the off request is retried until
                     -- acknowledged.
                     Boost_Requested := False;
                     Is_Sanitise := False;
                     Set_Fault (Boost_Failure);
                     Put_Event ("Request Boost off (time expired)");
                  end if; -- Remaining_Minutes > 0
               end if; --  Hour (Boost_Tine.Next_Boost_Time) = Hour (Clock) ...
               if Is_Comfortable and Previous_Hour < Comfort_Hour
                 and Comfort_Hour <= Hour (Next_Time, Time_Zone) then
                  -- Check that Comfort_Temperature is reached at least once
                  -- per day. The test should become true even if there has
                  -- been a significant jump forward in time.
                  Clear_Is_Comfortable;
                  Put_Event ("Reset to cold");
               end if; -- Is_Comfortable and Previous_Hour < ...
               Previous_Hour := Hour (Next_Time, Time_Zone);
               Synchronise;
               if Loop_Error_Count > 0 then
                  Put_Event ("Boost_Task loop recovered after" &
                               Loop_Error_Count'Img & " errors");
                  Loop_Error_Count := 0;
               end if; -- Loop_Error_Count > 0
            exception
               when Event : others =>
                  Set_Fault (Boost_Failure);
                  if Loop_Error_Count = 0 then
                     --  Only the first of consecutive errors is logged
                     Put_Error ("Boost_Task loop", Event);
                  end if; -- Loop_Error_Count = 0
                  if Loop_Error_Count < Natural'Last then
                     Loop_Error_Count := Loop_Error_Count + 1;
                  end if; -- Loop_Error_Count < Natural'Last
                  if Next_Time <= Clock then
                     --  Ensures the loop does not run continuously
                     Next_Time := Clock + Run_Interval;
                  end if; -- Next_Time <= Clock
            end; -- Boost loop exception block
         end select;
      end loop; -- Run_Boost
   exception
      when Event : others =>
         Set_Fault (Boost_Failure);
         Put_Error ("Boost Task", Event);
   end Boost_Task;

end Boost;
