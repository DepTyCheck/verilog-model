-- Seed: 2717936467447560796,6550258720498920545

library ieee;
use ieee.std_logic_1164.all;

entity lpugx is
  port (pyq : out std_logic; k : linkage std_logic_vector(1 downto 3));
end lpugx;

architecture eq of lpugx is
  
begin
  -- Multi-driven assignments
  pyq <= pyq;
  pyq <= 'L';
  pyq <= 'H';
  pyq <= pyq;
end eq;

library ieee;
use ieee.std_logic_1164.all;

entity mov is
  port (ihxpomdbdz : inout std_logic; j : inout integer; a : buffer real);
end mov;

library ieee;
use ieee.std_logic_1164.all;

architecture xpkpf of mov is
  signal mvbml : std_logic_vector(1 downto 3);
  signal asojmkvoji : std_logic;
  signal q : std_logic;
  signal cppmgfjyl : std_logic_vector(1 downto 3);
  signal slo : std_logic_vector(1 downto 3);
begin
  zgya : entity work.lpugx
    port map (pyq => ihxpomdbdz, k => slo);
  m : entity work.lpugx
    port map (pyq => ihxpomdbdz, k => cppmgfjyl);
  dhfwqogn : entity work.lpugx
    port map (pyq => q, k => slo);
  rxkboyxvd : entity work.lpugx
    port map (pyq => asojmkvoji, k => mvbml);
  
  -- Single-driven assignments
  a <= 8#4_5_2_2.0_5_3_1#;
  j <= j;
  
  -- Multi-driven assignments
  slo <= cppmgfjyl;
  ihxpomdbdz <= ihxpomdbdz;
  slo <= "";
  q <= ihxpomdbdz;
end xpkpf;



-- Seed after: 10247351016947711831,6550258720498920545
