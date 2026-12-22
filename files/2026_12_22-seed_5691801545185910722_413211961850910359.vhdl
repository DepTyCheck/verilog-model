-- Seed: 5691801545185910722,413211961850910359

library ieee;
use ieee.std_logic_1164.all;

entity x is
  port (jbrvrq : inout integer_vector(1 downto 4); jvegmnry : buffer real_vector(0 to 1); fl : in std_logic_vector(3 to 0));
end x;

architecture tfxvzh of x is
  
begin
  -- Single-driven assignments
  jvegmnry <= (8#4.1_0_7#, 3_3_2_0.4);
  jbrvrq <= (others => 0);
end tfxvzh;

entity xuz is
  port (zrb : out real; mvsdtukmv : linkage character);
end xuz;

library ieee;
use ieee.std_logic_1164.all;

architecture h of xuz is
  signal guyygwpvm : std_logic_vector(3 to 0);
  signal pmb : real_vector(0 to 1);
  signal ovplvrw : integer_vector(1 downto 4);
  signal t : real_vector(0 to 1);
  signal mr : integer_vector(1 downto 4);
  signal eznsqwf : std_logic_vector(3 to 0);
  signal adhadbmfs : real_vector(0 to 1);
  signal kyfu : integer_vector(1 downto 4);
  signal fpcjogre : std_logic_vector(3 to 0);
  signal ollik : real_vector(0 to 1);
  signal hdyvpnldp : integer_vector(1 downto 4);
begin
  rmotvgp : entity work.x
    port map (jbrvrq => hdyvpnldp, jvegmnry => ollik, fl => fpcjogre);
  xvqqdweizn : entity work.x
    port map (jbrvrq => kyfu, jvegmnry => adhadbmfs, fl => eznsqwf);
  ccpqujo : entity work.x
    port map (jbrvrq => mr, jvegmnry => t, fl => fpcjogre);
  tfdk : entity work.x
    port map (jbrvrq => ovplvrw, jvegmnry => pmb, fl => guyygwpvm);
  
  -- Multi-driven assignments
  guyygwpvm <= (others => '0');
end h;



-- Seed after: 16179913339614207993,413211961850910359
