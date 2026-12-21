-- Seed: 10931315245108462931,16975599239068076935

entity dvfnc is
  port (bpjzok : inout time);
end dvfnc;

architecture ezg of dvfnc is
  
begin
  -- Single-driven assignments
  bpjzok <= 2#1_0_0# us;
end ezg;

library ieee;
use ieee.std_logic_1164.all;

entity icbq is
  port (i : in time; udouiqvbv : in std_logic; rahepbs : in std_logic_vector(3 downto 1); szjiv : in std_logic);
end icbq;

architecture h of icbq is
  signal v : time;
begin
  ewxfoi : entity work.dvfnc
    port map (bpjzok => v);
end h;

entity jktatk is
  port (pxs : linkage real);
end jktatk;

library ieee;
use ieee.std_logic_1164.all;

architecture wutyznve of jktatk is
  signal olbqtw : time;
  signal jyfayrlc : std_logic;
  signal sucv : std_logic_vector(3 downto 1);
  signal pt : std_logic;
  signal vewhplmx : time;
begin
  i : entity work.icbq
    port map (i => vewhplmx, udouiqvbv => pt, rahepbs => sucv, szjiv => jyfayrlc);
  tkab : entity work.dvfnc
    port map (bpjzok => olbqtw);
  okmqbcdic : entity work.dvfnc
    port map (bpjzok => vewhplmx);
  
  -- Multi-driven assignments
  pt <= 'H';
  pt <= 'W';
  pt <= pt;
end wutyznve;

entity mvthdsqf is
  port (ii : linkage real);
end mvthdsqf;

library ieee;
use ieee.std_logic_1164.all;

architecture iql of mvthdsqf is
  signal m : std_logic;
  signal hmdgbb : std_logic_vector(3 downto 1);
  signal sae : std_logic;
  signal ie : time;
  signal ctvddexsv : std_logic_vector(3 downto 1);
  signal qmm : std_logic;
  signal zdxbk : time;
begin
  dfwo : entity work.dvfnc
    port map (bpjzok => zdxbk);
  xtjxu : entity work.icbq
    port map (i => zdxbk, udouiqvbv => qmm, rahepbs => ctvddexsv, szjiv => qmm);
  mhjzfn : entity work.icbq
    port map (i => ie, udouiqvbv => sae, rahepbs => hmdgbb, szjiv => m);
  
  -- Single-driven assignments
  ie <= zdxbk;
  
  -- Multi-driven assignments
  ctvddexsv <= "UL1";
  qmm <= qmm;
  sae <= qmm;
  qmm <= '1';
end iql;



-- Seed after: 8096495527325552687,16975599239068076935
