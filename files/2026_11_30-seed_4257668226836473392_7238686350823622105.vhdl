-- Seed: 4257668226836473392,7238686350823622105

library ieee;
use ieee.std_logic_1164.all;

entity dkp is
  port (kdxnvggapq : buffer std_logic; pgcwgyljbi : out boolean; roczll : out real_vector(4 downto 4));
end dkp;

architecture igvmkoxeia of dkp is
  
begin
  -- Single-driven assignments
  pgcwgyljbi <= pgcwgyljbi;
  roczll <= (others => 0.0_0_4);
  
  -- Multi-driven assignments
  kdxnvggapq <= kdxnvggapq;
  kdxnvggapq <= kdxnvggapq;
  kdxnvggapq <= 'X';
  kdxnvggapq <= 'L';
end igvmkoxeia;

library ieee;
use ieee.std_logic_1164.all;

entity tda is
  port (x : buffer std_logic; mbiidek : inout std_logic; m : out time_vector(2 to 4); ldsyppo : linkage integer_vector(2 downto 0));
end tda;

library ieee;
use ieee.std_logic_1164.all;

architecture jbmtqnqngv of tda is
  signal sphb : real_vector(4 downto 4);
  signal bfa : boolean;
  signal iib : real_vector(4 downto 4);
  signal tjpgohi : boolean;
  signal xaiekqu : std_logic;
  signal w : real_vector(4 downto 4);
  signal rhuugwgam : boolean;
  signal odveenuqh : real_vector(4 downto 4);
  signal mwzxg : boolean;
begin
  plx : entity work.dkp
    port map (kdxnvggapq => mbiidek, pgcwgyljbi => mwzxg, roczll => odveenuqh);
  amfwlsbn : entity work.dkp
    port map (kdxnvggapq => mbiidek, pgcwgyljbi => rhuugwgam, roczll => w);
  smen : entity work.dkp
    port map (kdxnvggapq => xaiekqu, pgcwgyljbi => tjpgohi, roczll => iib);
  ugs : entity work.dkp
    port map (kdxnvggapq => xaiekqu, pgcwgyljbi => bfa, roczll => sphb);
  
  -- Single-driven assignments
  m <= m;
  
  -- Multi-driven assignments
  mbiidek <= xaiekqu;
end jbmtqnqngv;

entity aiqjcb is
  port (twuv : linkage string(2 downto 4); xf : linkage time);
end aiqjcb;

library ieee;
use ieee.std_logic_1164.all;

architecture m of aiqjcb is
  signal cjhzaody : real_vector(4 downto 4);
  signal uparlnrd : boolean;
  signal ovuhrp : integer_vector(2 downto 0);
  signal o : time_vector(2 to 4);
  signal ecgbxrzi : std_logic;
  signal uda : real_vector(4 downto 4);
  signal egbjlly : boolean;
  signal nqkw : std_logic;
begin
  uizi : entity work.dkp
    port map (kdxnvggapq => nqkw, pgcwgyljbi => egbjlly, roczll => uda);
  znpmem : entity work.tda
    port map (x => nqkw, mbiidek => ecgbxrzi, m => o, ldsyppo => ovuhrp);
  afgwvyu : entity work.dkp
    port map (kdxnvggapq => nqkw, pgcwgyljbi => uparlnrd, roczll => cjhzaody);
  
  -- Multi-driven assignments
  nqkw <= 'W';
  ecgbxrzi <= 'X';
  ecgbxrzi <= ecgbxrzi;
end m;



-- Seed after: 5940011765235965830,7238686350823622105
