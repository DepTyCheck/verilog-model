-- Seed: 16196926780524516131,7238686350823622105

entity bszbot is
  port (gmbtlfsb : linkage bit_vector(2 downto 2); bcauk : out integer; s : out time);
end bszbot;

architecture zvfrvr of bszbot is
  
begin
  -- Single-driven assignments
  bcauk <= 1_4_4_3_1;
  s <= 1 min;
end zvfrvr;

library ieee;
use ieee.std_logic_1164.all;

entity csx is
  port (ftluha : in std_logic);
end csx;

architecture yfsee of csx is
  
begin
  
end yfsee;

entity ap is
  port (vnb : out integer; ppytn : inout time);
end ap;

library ieee;
use ieee.std_logic_1164.all;

architecture pkjiv of ap is
  signal ygunwmfbcr : integer;
  signal fy : bit_vector(2 downto 2);
  signal lfk : time;
  signal yyrirrusf : integer;
  signal geunrv : bit_vector(2 downto 2);
  signal x : std_logic;
begin
  dbpcxe : entity work.csx
    port map (ftluha => x);
  wlwtsxrtih : entity work.bszbot
    port map (gmbtlfsb => geunrv, bcauk => yyrirrusf, s => lfk);
  fikwkoa : entity work.bszbot
    port map (gmbtlfsb => fy, bcauk => ygunwmfbcr, s => ppytn);
  zznlaqmrhi : entity work.csx
    port map (ftluha => x);
  
  -- Single-driven assignments
  vnb <= 8#2#;
  
  -- Multi-driven assignments
  x <= '0';
  x <= x;
  x <= x;
  x <= '0';
end pkjiv;



-- Seed after: 8680354410532627060,7238686350823622105
