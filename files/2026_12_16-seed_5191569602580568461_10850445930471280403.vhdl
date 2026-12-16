-- Seed: 5191569602580568461,10850445930471280403

library ieee;
use ieee.std_logic_1164.all;

entity b is
  port (vtma : linkage std_logic_vector(3 to 2); zkhhi : inout std_logic_vector(3 to 4); q : linkage std_logic_vector(4 downto 4));
end b;

architecture fqkkjcsrja of b is
  
begin
  -- Multi-driven assignments
  zkhhi <= zkhhi;
end fqkkjcsrja;

library ieee;
use ieee.std_logic_1164.all;

entity zz is
  port (xqnmxrtxrn : linkage time_vector(4 downto 1); veli : in std_logic; jo : in std_logic);
end zz;

library ieee;
use ieee.std_logic_1164.all;

architecture yvlzdfrf of zz is
  signal lexkggo : std_logic_vector(3 to 4);
  signal sgttozk : std_logic_vector(3 to 2);
  signal evmsphmnup : std_logic_vector(4 downto 4);
  signal eehxcxoo : std_logic_vector(3 to 4);
  signal nzavui : std_logic_vector(3 to 2);
begin
  qzzidke : entity work.b
    port map (vtma => nzavui, zkhhi => eehxcxoo, q => evmsphmnup);
  tjgaae : entity work.b
    port map (vtma => sgttozk, zkhhi => lexkggo, q => evmsphmnup);
  pcyeujn : entity work.b
    port map (vtma => nzavui, zkhhi => eehxcxoo, q => evmsphmnup);
  
  -- Multi-driven assignments
  sgttozk <= "";
  nzavui <= "";
end yvlzdfrf;



-- Seed after: 5218112379867724765,10850445930471280403
