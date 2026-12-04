-- Seed: 7841480330836396301,9127757137519758991

library ieee;
use ieee.std_logic_1164.all;

entity lq is
  port (gpzoii : buffer std_logic; xnyq : in std_logic_vector(3 downto 0); xbf : linkage bit);
end lq;

architecture mizpjem of lq is
  
begin
  -- Multi-driven assignments
  gpzoii <= gpzoii;
  gpzoii <= '0';
  gpzoii <= '1';
  gpzoii <= gpzoii;
end mizpjem;

library ieee;
use ieee.std_logic_1164.all;

entity hhysnx is
  port (h : out std_logic_vector(2 to 1); yujxek : in boolean; zc : in bit);
end hhysnx;

library ieee;
use ieee.std_logic_1164.all;

architecture vt of hhysnx is
  signal ogdntd : bit;
  signal fwtezjbm : std_logic_vector(3 downto 0);
  signal yjjyaf : bit;
  signal bvv : std_logic_vector(3 downto 0);
  signal mz : bit;
  signal tc : bit;
  signal eaxhn : std_logic_vector(3 downto 0);
  signal c : std_logic;
begin
  kpdxfk : entity work.lq
    port map (gpzoii => c, xnyq => eaxhn, xbf => tc);
  tsvpipqs : entity work.lq
    port map (gpzoii => c, xnyq => eaxhn, xbf => mz);
  figwwpnto : entity work.lq
    port map (gpzoii => c, xnyq => bvv, xbf => yjjyaf);
  lgjis : entity work.lq
    port map (gpzoii => c, xnyq => fwtezjbm, xbf => ogdntd);
end vt;



-- Seed after: 2040776817250440603,9127757137519758991
