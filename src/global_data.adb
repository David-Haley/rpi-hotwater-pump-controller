--  This package defined the global variables used within the Pump Controller
--  packages.
--  Author    : David Haley
--  Created   : 24/10/2017
--  Last Edit : 20/12/2026

--  20261220 : Boost off at startup logged.
--  20261219 : UI_Server survives an unreachable broker at startup, shutdown
--  survives a terminated UI_Server. Boost task reliability changes, boost
--  state read at startup.
--  20261015 : MQTT keep alive times set to 60s, rebuilt with revised low level
--  gpio, I2C and SPI drivers.
--  20260823 : In User_Interface_Server, duplication of the field
--  Tank_Temperature corected by adding "_Status" to all the fault annunciators.
--  20260818 : Web server revised to use Ada Web Server. Incorrect build
--  20260819 retained.
--  20260817 : Web server integrated into hot_water_controller. correction to
--  Get_Status to return correct Controller_Up_Time and
--  Accumulated_Pump_Run_Time.
--  202260808 : Declaration of Status_Records moved here and Get_Status added.
--  The intention is to minimise overhead of serving data to the user interface.
--  20260807 : Configuration format changed from CSV to JSON and LCD
--  information changed.
--  20260717 : Boost element control now using Home Assistant via MQTT.
--  20260621 : AD_Sample_Pin pulse polarity inverted.
--  20260619 : Compiler warnings removed.
-- 20251019 : Setting of Fault table items now logged. Fault LED extinguished on
-- normal exit.
-- 20251017 : The pump stop logic changed to delay stopping when the
-- Maximum_Tank_Temperature is exceded. This should prevent short cycling by
-- ensuring some overshoot in temperature.
-- 20251012 : LCD display added.
-- 20250912 : Better value of correction cooeficient for Second order correction
-- in temperature.adb.
-- 20250911 : Second order correction precision increased in temperature.adb.
-- 20250506 : Start_Logger and Start_User_Interface removed, to remove startup
-- deadlock.
-- 20250503 : Barriers added to ensure that values are defined before being
-- read.
-- 20250501 : Updated due to removal of Start_Events from DJH.Events_and_Errors,
-- logging of configurstion file date and time added.
-- 20230913 : Home_Automation exception management revised, exception
-- termination revised and user interface only uses one fixes port allowing for
-- multiple instances on the same host.
-- 20230511 : Log files compacted by removal of leading spaces.
-- 20220820 :  Events_and_Errors move to DJH.Events_and_Errors.
-- 20220729 : Comfortable temperature reached event added and reset event
-- wording changed.
-- 20220723 : Event added for comfort reset.
-- 20220719 : Correction to test that calls Clear_Is_Comfortable, including
-- Time_Zone so local time rather than UTC is used.
-- 20220715 : Sanitise_Hour changed to Boost_Hour, various renames replaced
-- indirect calls to entries and _SV removed from entries.
-- 20220714 : The hour at which Is_Comfortable is reset is now user configurable
-- via Comfort_Hour. 
-- 20220607 : correction to safety boost logic.
-- 20220529 : Stop_Controller request removed removed, now shutdown through 
-- systemd/systemctl interface.
-- 20220523 : SIGTERM and ctrl C handlers provided to allow orderly shutdown.
-- 20220522 : Is_Comfortable added, Controller_States removed.
-- 20200506 : Port to native compiler and C language interface to SPI.
-- 20210725 : Interface version checking applied to all UI transactions.
-- 20210722 : Mandatory_Boost_Time added.
-- 20210624 : Logging of time changes provided.
-- 20210417 : Hot_Area_SV replaced by Average_Difference_SV.
-- 20210331 : Cold_Time_SV changed to HotArea_SV to reflect integration of
-- temperature difference. Increment_Run_time removed;
-- 20210306 : Start_Boost added
-- 20210304 : Two ports reinstated.
-- 20210304 : Unifued date and time strings, Client_Port removed allows for
-- multiple instances of the user interface even on the same machine.
-- 20210221 : Exception_Stop entry added to Main_Loop.
-- 20210220 : enhanced management of event and exception logging
-- 20200109 : Data log format changed to include pump run seconds instead of
-- '0' or '1' for the pump running or not running.
-- 20191010 : BluebellSt domain name changed to 19Bluebell4161.net.au, also new
-- DNS server does not require fully qualified local names.
-- 20190813 : Correction to Logger task in Data_Logger. Was not creating a new
-- file for each day.
-- 20190731 : Provision of better management for big steps forward in Clock.
-- 20190416 : Boost production build without debug code.
-- 20190408 : Boost logic corrected, debug code retained
-- 20190407 : Boost debug build
-- 20190406 : Next_Boost_Time etc added
-- 20190307 : Centralised event logging in data_logger package. Export Cold_Time
-- to user interface.
-- 20190306 : Cold_Time etc added
-- 20190226 : New build with accumulated pump time being recorded in event file
-- and absence of accumulated time files being recorded in error file.
-- 20190216 : New build with next logging file commit time made available to
-- user interface.
-- 20190205 : New build with second order correction to temperature added.
-- 20190124 : Controller_Version added
-- 20171109 : Pump_Run_Time set to 0 when pump is not running
-- 20171106 : Controller up time added
-- 20171103 : Controller_States migrated here

with Ada.Calendar.Time_Zones; use Ada.Calendar.Time_Zones;
with Ada.Calendar.Formatting; use Ada.Calendar.Formatting;
with RPi_GPIO; use RPi_GPIO;
with Configuration; use Configuration;

package body Global_Data is

   type Difference_indices is mod Maximum_Hot_Delays'Last;

   type Difference_Buffers is array (Difference_indices) of
     Temperature_Differences;

   File_Commit_Interval : constant Duration := 3600.0;
   -- Commit logging files once per hour

   Pump_Relay : constant GPIO_Pins := Gen1;
   Fault_LED : constant GPIO_Pins := Gen2;

   function Controller_Version return Version_String is ("20261220");
   
   -- Barriers have only been provided where a value could be undefined during
   -- startup. Barriers are not required where the variables are actually
   -- initialised in in this package.

   protected Controller_State is

      entry Tank_Temperature (Result : out Temperatures);

      entry Panel_Temperature (Result : out Temperatures);

      function Pump_Run return Boolean;

      function Pump_Run_Time return Day_Seconds;

      procedure Get_Previous_Run (Previous_Run_Duration : out Day_Seconds;
                                  Previous_Run_Time : out Ada.Calendar.Time);

      entry Average_Difference (Result : out Temperature_Differences);

      entry Accumulated_Pump_Run_Time (Result : out Accumulated_Times);

      function Up_Time return Accumulated_Times;

      entry Next_Boost (Result : out Boost_Times);
      
      function Is_Comfortable return Boolean;

      function Read_Fault_Table return Fault_Tables;

      procedure Write_Temperature (Tank : in Temperatures;
                                   Panel : in Temperatures);

      procedure Pump_Start;

      procedure Pump_Stop;

      procedure Write_Accumulated_Time (Run_Time : in Accumulated_Times);

      procedure Write_Next_Boost_Time (Boost_Time : in Boost_Times);
      
      procedure Set_Is_Comfortable;
      
      procedure Clear_Is_Comfortable;

      procedure Set_Fault (Fault_Type : in Fault_Types);

      procedure Clear_Fault (Fault_Type : in Fault_Types);

   private
      Defined_Temperature, Defined_Accumulated_Time, Defined_Boost_Time
        : Boolean := False; -- Initialise barriers
      Panel_Temperature_SV, Tank_Tempetature_SV : Temperatures := 0.0;
      Difference_Buffer : Difference_Buffers := [others => 0.0];
      -- Contains history of Panel_Temperature - Tank_Temperature
      Last_Write : Difference_indices := Difference_indices'First;
      -- Recordes last element of Difference_Buffer which was updated
      Average_Difference_SV : Temperature_Differences := 0.0;
      Pump_Run_SV, Pump_Was_Running_SV : Boolean := False;
      Previous_Run_Time_SV : Ada.Calendar.Time := Ada.Calendar.Clock;
      Pump_Run_Time_SV, Previous_Run_Duration_SV : Day_Seconds := 0;
      Accumulated_Pump_Run_Time_SV : Accumulated_Times := 0;
      Up_Time_SV : Accumulated_Times := 0;
      Boost_Time_SV : Boost_Times;
      Is_Comfortable_SV : Boolean := False;
      -- Records if Comfortable temperature has been reached since Comfort_Hour
      -- each day.
      Fault_Table : Fault_Tables := [others => False];
      -- Initialised to no fault
   end Controller_State;

   protected body Controller_State is

      entry Tank_Temperature (Result : out Temperatures)
        when Defined_Temperature is
        
      begin -- Tank_Temperature
         Result := Tank_Tempetature_SV;
      end Tank_Temperature;

      entry Panel_Temperature (Result : out Temperatures)
        when Defined_Temperature is
      
      begin -- Panel_Temperature
         Result := Panel_Temperature_SV;
      end Panel_Temperature;

      function Pump_Run return Boolean is (Pump_Run_SV);

      function Pump_Run_Time return Day_Seconds is (Pump_Run_Time_SV);

      procedure Get_Previous_Run (Previous_Run_Duration : out Day_Seconds;
                                  Previous_Run_Time : out Ada.Calendar.Time) is

         --  If the pump has not run since the controller was started then the
         --  run duration will be 0 and the time will be the controller start
         --  time.
      
      begin -- Get_Previous_Run
         Previous_Run_Duration := Previous_Run_Duration_SV;
         Previous_Run_Time := Previous_Run_Time_SV;
      end Get_Previous_Run;

      entry Accumulated_Pump_Run_Time (result : out Accumulated_Times)
        when Defined_Accumulated_Time is
        
      begin -- Accumulated_Pump_Run_Time
         Result := Accumulated_Pump_Run_Time_SV;
      end Accumulated_Pump_Run_Time;

      entry Average_Difference (Result : out Temperature_Differences)
        when Defined_Temperature is
        
      begin -- Average_Difference
         Result := Average_Difference_SV;
      end Average_Difference;

      function Up_Time return Accumulated_Times is (Up_Time_SV);

      entry Next_Boost (Result : out Boost_Times) when Defined_Boost_Time is
        
      begin -- Next_Boost
         Result := Boost_Time_SV;
      end Next_Boost;
      
      function Is_Comfortable return Boolean is (Is_Comfortable_SV);

      function Read_Fault_Table return Fault_Tables is (Fault_Table);

      procedure Write_Temperature (Tank : in Temperatures;
                                   Panel : in Temperatures) is

         -- Assumed that Write_Temperature is called once per second to update
         -- time dependent state variables.

      begin -- Write_Temperature
         Panel_Temperature_SV := Panel;
         Tank_Tempetature_SV := Tank;
         Last_Write := Last_Write + 1;
         Difference_Buffer (Last_Write) :=
           Panel_Temperature_SV - Tank_Tempetature_SV;
         if Maximum_Hot_Delay > 0 then
            Average_Difference_SV := 0.0;
            for I in Difference_indices range 0 ..
              Difference_indices (Maximum_Hot_Delay - 1) loop
               Average_Difference_SV := Average_Difference_SV +
                 (Difference_Buffer (Last_Write - I) /
                      Controller_Reals (Maximum_Hot_Delay));
            end loop; -- I in Difference_indices range 0 ...
         end if; -- Maximum_Hot_Delay > 0
         Up_Time_SV := @ + 1;
         if Pump_Run_SV then
            Pump_Run_Time_SV := @ + 1;
            Accumulated_Pump_Run_Time_SV := @ + 1;
         else
            Pump_Run_Time_SV := 0;
         end if; -- Pump_Run_SV
         Defined_Temperature := True;
      end Write_Temperature;

      procedure Pump_Start is

      begin -- Pump_Start
         Pump_Run_SV := True;
         Write_Pin (Pin_High, Pump_Relay);
         Pump_Was_Running_SV := True;
      end Pump_Start;

      procedure Pump_Stop is

      begin -- Pump_Stop
         Pump_Run_SV := False;
         Write_Pin (Pin_Low, Pump_Relay);
         --  There is an assumption here that the temperature and hence
         --  Pump_Run_Time_SV is updated before decision call to Pump_Stop,
         --  during notmsl execution.
         if Pump_Was_Running_SV then
            Previous_Run_Duration_SV := Pump_Run_Time_SV;
            Previous_Run_Time_SV := Ada.Calendar.Clock;
            Pump_Was_Running_SV := False;
         end if; -- Pump_Was_Running_SV
      end Pump_Stop;

      procedure Write_Accumulated_Time (Run_Time : in Accumulated_Times) is

      begin -- Write_Accumulated_Time
         Accumulated_Pump_Run_Time_SV := Run_Time;
         Defined_Accumulated_Time := True;
      end Write_Accumulated_Time;

      procedure Write_Next_Boost_Time (Boost_Time : in Boost_Times) is

      begin -- Write_Next_Boost_Time
         Boost_Time_SV := Boost_Time;
         Defined_Boost_Time := True;
      end Write_Next_Boost_Time;
      
      procedure Set_Is_Comfortable is
      
      begin -- Set_Is_Comfortable
         Controller_State.Is_Comfortable_SV := True;
      end Set_Is_Comfortable;
      
      procedure Clear_Is_Comfortable is
      
      begin -- Clear_Is_Comfortable
         Controller_State.Is_Comfortable_SV := False;
      end Clear_Is_Comfortable;

      procedure Set_Fault (Fault_Type : Fault_Types) is

      begin -- Set_Fault
         Fault_Table (Fault_Type) := True;
         Write_Pin (Pin_High, Fault_LED);
      end Set_Fault;

      procedure Clear_Fault (Fault_Type : Fault_Types) is

         Is_Fault : Boolean := False;

      begin -- Clear_Fault
         Fault_Table (Fault_Type) := False;
         for Fault_Index in Fault_Types loop
            Is_Fault := @ or Fault_Table (Fault_Index);
         end loop; -- Fault_Index
         if not Is_Fault then
            Write_Pin (Pin_Low, Fault_LED);
         end if; -- not Is_Fault
      end Clear_Fault;

   end Controller_State;

   function On_The_Hour (T : in Time) return Time is
      
      -- Effectively rounds T down such that minutes and seconds are zero

      Year : Year_Number;
      Month : Month_Number;
      Day : Day_Number;
      This_Hour : Hour_Number;
      Minute : Minute_Number;
      Second : Second_Number;
      Sub_Second : Second_Duration;
      Leap_Second : Boolean;

   begin -- On_The_Hour
      Split (T, Year, Month, Day,
             This_Hour, Minute, Second, Sub_Second,
             Leap_Second, UTC_Time_Offset (T));
      return Time_Of (Year, Month, Day,
                      This_Hour, 0, 0, 0.0,
                      Leap_Second, UTC_Time_Offset (T));
   end On_The_Hour;

   protected File_Commit_Time is

      procedure Set_Next_File_Commit_Time;
      -- Sets time for next file commit

      function Get_Next_File_Commit_Time return Time;
      -- Gets time of next file commit

   private

      Commit_Time : Time := On_The_Hour (Clock) + File_Commit_Interval;
      -- Once per hour on the hour, first commit could be less than one hour
      -- after start.

   end File_Commit_Time;

   protected body File_Commit_Time is

      procedure Set_Next_File_Commit_Time is
         -- Sets time for next file commit

      begin -- Set_Next_File_Commit_Time
         Commit_Time := @ + File_Commit_Interval;
      end Set_Next_File_Commit_Time;

      function Get_Next_File_Commit_Time return Time is
         (Commit_Time);
         -- Gets time of next file commit

   end File_Commit_Time;
   
   -- Externally visible subprograms related to Controller state are below.

   function Tank_Temperature return Temperatures is
   
      Result : Temperatures;
   
   begin -- Tank_Temperature
      Controller_State.Tank_Temperature (Result);
      return Result;
   end Tank_Temperature;

   function Panel_Temperature return Temperatures is
   
      Result : Temperatures;
   
   begin -- Panel_Temperature
      Controller_State.Panel_Temperature (Result);
      return Result;
   end Panel_Temperature;

   function Pump_Run return Boolean is (Controller_State.Pump_Run);

   function Pump_Run_Time return Day_Seconds is
     (Controller_State.Pump_Run_Time);

   function Average_Difference return Temperature_Differences is
   
      Result : Temperature_Differences;
   
   begin -- Average_Difference
      Controller_State.Average_Difference (Result);
      return Result;
   end Average_Difference;

   function Accumulated_Pump_Run_Time return Accumulated_Times is
   
      Result : Accumulated_Times;
      
   begin -- Accumulated_Pump_Run_Time
      Controller_State.Accumulated_Pump_Run_Time (Result);
      return Result;
   end Accumulated_Pump_Run_Time;

   function Up_Time return Accumulated_Times is (Controller_State.Up_Time);

   function Next_Boost return Boost_Times is
   
      Result : Boost_Times;
   
   begin -- Next_Boost
      Controller_State.Next_Boost (Result);
      return Result;
   end Next_Boost;

   function Is_Comfortable return Boolean is (Controller_State.Is_Comfortable);

   function Read_Fault_Table return Fault_Tables is
     (Controller_State.Read_Fault_Table);

   function Get_Status return Status_Records is

      Result : Status_Records;

   begin -- Get_Status
      Result.Controller_Version := Controller_Version;
      Result.Controller_Time := Clock;
      Result.Controller_Up_Time := Controller_State.Up_Time;
      Controller_State.Panel_Temperature (Result.Panel_Temperature);
      Controller_State.Tank_Temperature (Result.Tank_Temperature);
      Controller_State.Average_Difference (Result.Average_Difference);
      Result.Is_Comfortable := Controller_State.Is_Comfortable;
      Result.Pump_Run := Controller_State.Pump_Run;
      Result.Pump_Run_Time := Controller_State.Pump_Run_Time;
      Controller_State.Accumulated_Pump_Run_Time
        (Result.Accumulated_Pump_Run_Time);
      Controller_State.Get_Previous_Run (Result.Previous_Run_Duration,
                                         Result.Previous_Run_Time);
      Result.Next_File_Commit_Time :=
        File_Commit_Time.Get_Next_File_Commit_Time;
      Controller_State.Next_Boost (Result.Next_Boost_Time);
      Result.Fault_Table := Controller_State.Read_Fault_Table;
      return Result;
   end Get_Status;

   function Get_Next_File_Commit_Time return Time is
      (File_Commit_Time.Get_Next_File_Commit_Time);

   procedure Write_Temperature (Tank : in Temperatures;
                                Panel : in Temperatures) is
                                
   begin -- Write_Temperature
      Controller_State.Write_Temperature (Tank, Panel);
   end Write_Temperature;

   procedure Pump_Start is
   
   begin -- Pump_Start
      Controller_State.Pump_Start;
   end Pump_Start;

   procedure Pump_Stop is
   
   begin -- Pump_Stop
      Controller_State.Pump_Stop;
   end Pump_Stop;

   procedure Write_Accumulated_Time (Run_Time : in Accumulated_Times) is
   
   begin -- Write_Accumulated_Time
      Controller_State.Write_Accumulated_Time (Run_Time);
   end Write_Accumulated_Time;

   procedure Write_Next_Boost_Time (Boost_Time : in Boost_Times) is
   
   begin -- Write_Next_Boost_Time
      Controller_State.Write_Next_Boost_Time (Boost_Time);
   end Write_Next_Boost_Time;

   procedure Set_Is_Comfortable is
   
   begin -- Set_Is_Comfortable
      Controller_State.Set_Is_Comfortable;
   end Set_Is_Comfortable;

   procedure Clear_Is_Comfortable is
   
   begin -- Clear_Is_Comfortable
      Controller_State.Clear_Is_Comfortable;
   end Clear_Is_Comfortable;

   procedure Set_Fault (Fault_Type : in Fault_Types) is
   
   begin -- Set_Fault
      Controller_State.Set_Fault (Fault_Type);
   end Set_Fault;

   procedure Clear_Fault (Fault_Type : in Fault_Types) is
   
   begin -- Clear_Fault
      Controller_State.Clear_Fault (Fault_Type);
   end Clear_Fault;

   procedure Set_Next_File_Commit_Time is

   begin -- Set_Next_File_Commit_Time
      File_Commit_Time.Set_Next_File_Commit_Time;
   end Set_Next_File_Commit_Time;

begin -- Global_Data
   Bind_Pin (Pump_Relay, Out_Pin);
   Write_Pin (Pin_Low, Pump_Relay);
   Bind_Pin (Fault_LED, Out_Pin);
   Write_Pin (Pin_Low, Fault_LED);
end Global_Data;
