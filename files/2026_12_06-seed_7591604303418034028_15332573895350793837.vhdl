-- Seed: 7591604303418034028,15332573895350793837

library ieee;
use ieee.std_logic_1164.all;

entity jcsoagghd is
  port (hvuz : buffer std_logic_vector(2 to 0));
end jcsoagghd;

architecture xsd of jcsoagghd is
  
begin
  -- Multi-driven assignments
  hvuz <= (others => '0');
end xsd;

entity nufbycng is
  port (df : in integer);
end nufbycng;

library ieee;
use ieee.std_logic_1164.all;

architecture suy of nufbycng is
  signal n : std_logic_vector(2 to 0);
begin
  icvk : entity work.jcsoagghd
    port map (hvuz => n);
  ysdfoyhoz : entity work.jcsoagghd
    port map (hvuz => n);
  
  -- Multi-driven assignments
  n <= n;
  n <= (others => '0');
  n <= n;
  n <= n;
end suy;

library ieee;
use ieee.std_logic_1164.all;

entity jk is
  port (ukqqzbzs : out std_logic_vector(4 downto 2));
end jk;

library ieee;
use ieee.std_logic_1164.all;

architecture hjv of jk is
  signal rnsiqz : std_logic_vector(2 to 0);
  signal trw : std_logic_vector(2 to 0);
begin
  qkdutnvsu : entity work.jcsoagghd
    port map (hvuz => trw);
  pexb : entity work.jcsoagghd
    port map (hvuz => trw);
  asmrnx : entity work.jcsoagghd
    port map (hvuz => rnsiqz);
  
  -- Multi-driven assignments
  ukqqzbzs <= ('1', 'Z', '-');
  ukqqzbzs <= ukqqzbzs;
  trw <= rnsiqz;
end hjv;



-- Seed after: 14310713546084723628,15332573895350793837
