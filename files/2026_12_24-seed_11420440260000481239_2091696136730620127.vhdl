-- Seed: 11420440260000481239,2091696136730620127

library ieee;
use ieee.std_logic_1164.all;

entity c is
  port (qrtzh : in std_logic; gzln : in std_logic_vector(2 to 3); kfbftpsq : inout bit; rolsrhdr : inout std_logic_vector(3 to 1));
end c;

architecture eqynvzuzb of c is
  
begin
  -- Single-driven assignments
  kfbftpsq <= kfbftpsq;
  
  -- Multi-driven assignments
  rolsrhdr <= "";
  rolsrhdr <= (others => '0');
  rolsrhdr <= (others => '0');
  rolsrhdr <= (others => '0');
end eqynvzuzb;

entity tcoeuo is
  port (nxdmqzghsn : in bit_vector(1 downto 2));
end tcoeuo;

library ieee;
use ieee.std_logic_1164.all;

architecture ue of tcoeuo is
  signal jzuhfae : bit;
  signal qqkqmhqzwu : std_logic_vector(2 to 3);
  signal u : std_logic;
  signal l : std_logic_vector(3 to 1);
  signal jpsvladd : bit;
  signal yezc : std_logic_vector(2 to 3);
  signal iscso : std_logic;
begin
  lbjucecqt : entity work.c
    port map (qrtzh => iscso, gzln => yezc, kfbftpsq => jpsvladd, rolsrhdr => l);
  wa : entity work.c
    port map (qrtzh => u, gzln => qqkqmhqzwu, kfbftpsq => jzuhfae, rolsrhdr => l);
  
  -- Multi-driven assignments
  iscso <= 'X';
end ue;

entity poaouzc is
  port (rmsmlmbllk : buffer integer; vpeppoauc : buffer integer; qhrcjm : inout time);
end poaouzc;

library ieee;
use ieee.std_logic_1164.all;

architecture myvpt of poaouzc is
  signal pxhl : std_logic_vector(3 to 1);
  signal r : bit;
  signal nsjmw : std_logic_vector(2 to 3);
  signal boltmdocg : std_logic_vector(3 to 1);
  signal uxtnrtdfou : bit;
  signal gfsbsjj : std_logic_vector(2 to 3);
  signal bvxmnjodc : std_logic;
begin
  mrwadpa : entity work.c
    port map (qrtzh => bvxmnjodc, gzln => gfsbsjj, kfbftpsq => uxtnrtdfou, rolsrhdr => boltmdocg);
  hjbrj : entity work.c
    port map (qrtzh => bvxmnjodc, gzln => nsjmw, kfbftpsq => r, rolsrhdr => pxhl);
  
  -- Single-driven assignments
  rmsmlmbllk <= 2#0_1_1_0_1#;
  vpeppoauc <= 2#0001#;
  qhrcjm <= 1 sec;
  
  -- Multi-driven assignments
  boltmdocg <= (others => '0');
  pxhl <= boltmdocg;
  bvxmnjodc <= 'W';
end myvpt;

entity hxebskzm is
  port (lyryo : buffer real_vector(4 to 1); oiejk : out time_vector(3 downto 1); lt : linkage time);
end hxebskzm;

architecture cboyrngsbt of hxebskzm is
  
begin
  -- Single-driven assignments
  oiejk <= oiejk;
end cboyrngsbt;



-- Seed after: 3474290275340807013,2091696136730620127
