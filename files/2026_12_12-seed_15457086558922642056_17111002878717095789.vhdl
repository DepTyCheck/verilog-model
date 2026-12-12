-- Seed: 15457086558922642056,17111002878717095789

entity buapenm is
  port (cmdgqjcor : inout bit_vector(3 downto 1); vgh : inout time; ohllp : inout real; mjmdejyll : linkage integer);
end buapenm;

architecture fngqbu of buapenm is
  
begin
  -- Single-driven assignments
  vgh <= 1 sec;
  ohllp <= 2#0_1.0_1_1#;
end fngqbu;

library ieee;
use ieee.std_logic_1164.all;

entity gvmj is
  port (nbwjztt : inout time; rqtjzaz : out string(3 to 5); rdsqrkrw : out integer; ax : inout std_logic_vector(2 to 1));
end gvmj;

architecture ex of gvmj is
  
begin
  -- Single-driven assignments
  rqtjzaz <= ('b', 'w', 'v');
  nbwjztt <= nbwjztt;
  rdsqrkrw <= 4_4;
end ex;

library ieee;
use ieee.std_logic_1164.all;

entity rvcw is
  port (n : inout std_logic; edkrmev : in integer; emqqayyx : linkage integer);
end rvcw;

library ieee;
use ieee.std_logic_1164.all;

architecture nfxfpusu of rvcw is
  signal af : std_logic_vector(2 to 1);
  signal mzyb : integer;
  signal hdtsza : string(3 to 5);
  signal yxinwrsv : time;
begin
  fuxgfl : entity work.gvmj
    port map (nbwjztt => yxinwrsv, rqtjzaz => hdtsza, rdsqrkrw => mzyb, ax => af);
end nfxfpusu;

entity pncinx is
  port (jickdb : buffer integer_vector(1 downto 0); jlcq : in boolean; u : linkage integer; htbpw : out real_vector(0 to 0));
end pncinx;

library ieee;
use ieee.std_logic_1164.all;

architecture rtresz of pncinx is
  signal sgqary : real;
  signal vzn : time;
  signal ai : bit_vector(3 downto 1);
  signal mowe : integer;
  signal idti : std_logic;
  signal bhvdve : integer;
  signal achnnhlsui : real;
  signal mimmzhmpj : time;
  signal jtaf : bit_vector(3 downto 1);
begin
  ixw : entity work.buapenm
    port map (cmdgqjcor => jtaf, vgh => mimmzhmpj, ohllp => achnnhlsui, mjmdejyll => bhvdve);
  yeoucdgkke : entity work.rvcw
    port map (n => idti, edkrmev => mowe, emqqayyx => u);
  npfud : entity work.buapenm
    port map (cmdgqjcor => ai, vgh => vzn, ohllp => sgqary, mjmdejyll => mowe);
end rtresz;



-- Seed after: 9262071586523791995,17111002878717095789
