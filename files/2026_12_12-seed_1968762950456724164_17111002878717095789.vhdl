-- Seed: 1968762950456724164,17111002878717095789

library ieee;
use ieee.std_logic_1164.all;

entity pnuznsd is
  port (kxzbfcun : in std_logic_vector(1 downto 4); xmsjajofsr : buffer std_logic; gnunuspv : linkage time_vector(0 to 2));
end pnuznsd;

architecture ci of pnuznsd is
  
begin
  -- Multi-driven assignments
  xmsjajofsr <= '0';
  xmsjajofsr <= '1';
  xmsjajofsr <= xmsjajofsr;
  xmsjajofsr <= xmsjajofsr;
end ci;

library ieee;
use ieee.std_logic_1164.all;

entity p is
  port (jfkejyuwq : in real; pnc : linkage integer; t : out std_logic; fyvomgtclx : inout bit_vector(0 to 2));
end p;

library ieee;
use ieee.std_logic_1164.all;

architecture likuz of p is
  signal yfvrz : time_vector(0 to 2);
  signal l : std_logic_vector(1 downto 4);
begin
  mb : entity work.pnuznsd
    port map (kxzbfcun => l, xmsjajofsr => t, gnunuspv => yfvrz);
  
  -- Multi-driven assignments
  t <= 'H';
  l <= l;
  t <= '1';
  t <= 'H';
end likuz;

library ieee;
use ieee.std_logic_1164.all;

entity gdcpqlwg is
  port (tgvh : out std_logic);
end gdcpqlwg;

library ieee;
use ieee.std_logic_1164.all;

architecture afrnxmaerr of gdcpqlwg is
  signal pmmxo : time_vector(0 to 2);
  signal ji : std_logic;
  signal kwlpuvqayx : time_vector(0 to 2);
  signal qnjgeoujg : std_logic;
  signal xtrpjweqy : time_vector(0 to 2);
  signal cbthiplhao : std_logic_vector(1 downto 4);
  signal qbzrbdv : time_vector(0 to 2);
  signal xynoh : std_logic_vector(1 downto 4);
begin
  htfzr : entity work.pnuznsd
    port map (kxzbfcun => xynoh, xmsjajofsr => tgvh, gnunuspv => qbzrbdv);
  ophridtx : entity work.pnuznsd
    port map (kxzbfcun => cbthiplhao, xmsjajofsr => tgvh, gnunuspv => xtrpjweqy);
  mxkzizalu : entity work.pnuznsd
    port map (kxzbfcun => cbthiplhao, xmsjajofsr => qnjgeoujg, gnunuspv => kwlpuvqayx);
  aqe : entity work.pnuznsd
    port map (kxzbfcun => xynoh, xmsjajofsr => ji, gnunuspv => pmmxo);
end afrnxmaerr;



-- Seed after: 13103301685353552456,17111002878717095789
