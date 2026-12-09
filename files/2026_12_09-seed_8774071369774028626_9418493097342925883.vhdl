-- Seed: 8774071369774028626,9418493097342925883

library ieee;
use ieee.std_logic_1164.all;

entity t is
  port (siru : linkage integer; kxzcmrc : out std_logic; tljfgyfs : inout std_logic_vector(1 downto 4); pqvz : in integer);
end t;

architecture ejzofu of t is
  
begin
  -- Multi-driven assignments
  tljfgyfs <= "";
end ejzofu;

entity zfurnucuoh is
  port (m : inout real; mepzuz : out time);
end zfurnucuoh;

library ieee;
use ieee.std_logic_1164.all;

architecture tvirrntfj of zfurnucuoh is
  signal nxqthmxkkw : std_logic_vector(1 downto 4);
  signal zdz : std_logic;
  signal u : integer;
  signal pu : std_logic_vector(1 downto 4);
  signal bmsjm : std_logic;
  signal zkbwef : integer;
begin
  w : entity work.t
    port map (siru => zkbwef, kxzcmrc => bmsjm, tljfgyfs => pu, pqvz => u);
  qccfxcgd : entity work.t
    port map (siru => u, kxzcmrc => zdz, tljfgyfs => nxqthmxkkw, pqvz => zkbwef);
  
  -- Single-driven assignments
  m <= 0.41244;
  mepzuz <= 2#0# ms;
  
  -- Multi-driven assignments
  zdz <= bmsjm;
  pu <= pu;
end tvirrntfj;

library ieee;
use ieee.std_logic_1164.all;

entity bokrjts is
  port (ybkovjhhz : linkage std_logic_vector(1 downto 3); jaeoydwlgt : linkage std_logic);
end bokrjts;

library ieee;
use ieee.std_logic_1164.all;

architecture eevp of bokrjts is
  signal vekpioo : integer;
  signal vshwke : std_logic_vector(1 downto 4);
  signal ov : integer;
  signal uadxk : std_logic_vector(1 downto 4);
  signal hekmhmgh : std_logic;
  signal vbivdex : integer;
begin
  gt : entity work.t
    port map (siru => vbivdex, kxzcmrc => hekmhmgh, tljfgyfs => uadxk, pqvz => ov);
  sgowrabzkp : entity work.t
    port map (siru => ov, kxzcmrc => hekmhmgh, tljfgyfs => vshwke, pqvz => vekpioo);
  
  -- Single-driven assignments
  vekpioo <= vbivdex;
  
  -- Multi-driven assignments
  vshwke <= uadxk;
  hekmhmgh <= '0';
  vshwke <= (others => '0');
  hekmhmgh <= 'H';
end eevp;



-- Seed after: 4493224619921384650,9418493097342925883
