-- Seed: 4683367698450059893,14388069477362555709

library ieee;
use ieee.std_logic_1164.all;

entity bickixrfv is
  port (t : out std_logic_vector(1 downto 3); w : buffer severity_level; mfq : in time_vector(4 downto 0));
end bickixrfv;

architecture a of bickixrfv is
  
begin
  -- Single-driven assignments
  w <= NOTE;
  
  -- Multi-driven assignments
  t <= t;
end a;

library ieee;
use ieee.std_logic_1164.all;

entity voevbbkfz is
  port (mrdnyi : in std_logic; lbn : buffer bit_vector(3 to 2); mqqjga : linkage time_vector(4 to 1); qrzecv : inout boolean_vector(3 downto 0));
end voevbbkfz;

architecture zpkl of voevbbkfz is
  
begin
  -- Single-driven assignments
  qrzecv <= qrzecv;
  lbn <= (others => '0');
end zpkl;

entity xmtsagcc is
  port (ibfmpc : buffer integer; iuqnwleji : out time);
end xmtsagcc;

library ieee;
use ieee.std_logic_1164.all;

architecture bpiroi of xmtsagcc is
  signal pzxnym : severity_level;
  signal nowv : severity_level;
  signal zq : std_logic_vector(1 downto 3);
  signal ppmt : time_vector(4 downto 0);
  signal wow : severity_level;
  signal rwslnukkmk : std_logic_vector(1 downto 3);
  signal t : time_vector(4 downto 0);
  signal igcqtdcjem : severity_level;
  signal njdqnucgpx : std_logic_vector(1 downto 3);
begin
  nlirawo : entity work.bickixrfv
    port map (t => njdqnucgpx, w => igcqtdcjem, mfq => t);
  msshp : entity work.bickixrfv
    port map (t => rwslnukkmk, w => wow, mfq => ppmt);
  qoqq : entity work.bickixrfv
    port map (t => zq, w => nowv, mfq => t);
  me : entity work.bickixrfv
    port map (t => njdqnucgpx, w => pzxnym, mfq => ppmt);
  
  -- Single-driven assignments
  iuqnwleji <= 01.140 ps;
  ppmt <= (8#05714.53717# us, 16#8_7_4_6# ps, 2#1.11010# ns, 16#F# us, 1 hr);
  
  -- Multi-driven assignments
  njdqnucgpx <= (others => '0');
  njdqnucgpx <= njdqnucgpx;
end bpiroi;



-- Seed after: 8165090391276264543,14388069477362555709
