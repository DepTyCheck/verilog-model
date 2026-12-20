-- Seed: 4724371795333994524,14388069477362555709

library ieee;
use ieee.std_logic_1164.all;

entity giwi is
  port (vkydjaefdc : in std_logic_vector(2 to 4); csyu : buffer time; dyh : out std_logic; oj : inout std_logic_vector(0 downto 2));
end giwi;

architecture psv of giwi is
  
begin
  -- Single-driven assignments
  csyu <= csyu;
  
  -- Multi-driven assignments
  oj <= oj;
  oj <= oj;
  oj <= oj;
  oj <= oj;
end psv;

library ieee;
use ieee.std_logic_1164.all;

entity hmckkan is
  port (ugodlfzg : linkage std_logic_vector(3 downto 4); ok : inout bit_vector(1 downto 0); lgeyof : buffer integer);
end hmckkan;

library ieee;
use ieee.std_logic_1164.all;

architecture zwfypeyglv of hmckkan is
  signal onktoruxk : std_logic_vector(0 downto 2);
  signal t : std_logic;
  signal gbwxlh : time;
  signal nlqlqdvs : std_logic_vector(2 to 4);
begin
  kngfvls : entity work.giwi
    port map (vkydjaefdc => nlqlqdvs, csyu => gbwxlh, dyh => t, oj => onktoruxk);
  
  -- Single-driven assignments
  ok <= ('0', '0');
  lgeyof <= 2#0_0_0_1_1#;
  
  -- Multi-driven assignments
  onktoruxk <= onktoruxk;
end zwfypeyglv;

library ieee;
use ieee.std_logic_1164.all;

entity sv is
  port (vntcsnyaf : buffer severity_level; fft : out std_logic_vector(4 downto 2));
end sv;

library ieee;
use ieee.std_logic_1164.all;

architecture ek of sv is
  signal qrgfx : std_logic_vector(0 downto 2);
  signal admdju : std_logic;
  signal t : time;
  signal befkhf : std_logic_vector(2 to 4);
begin
  svfslwc : entity work.giwi
    port map (vkydjaefdc => befkhf, csyu => t, dyh => admdju, oj => qrgfx);
  
  -- Single-driven assignments
  vntcsnyaf <= WARNING;
  
  -- Multi-driven assignments
  fft <= ('H', '0', 'W');
  fft <= fft;
  admdju <= admdju;
end ek;

library ieee;
use ieee.std_logic_1164.all;

entity zhglfwhq is
  port (x : in integer; obonkrty : linkage integer; ed : buffer std_logic; zf : inout time);
end zhglfwhq;

library ieee;
use ieee.std_logic_1164.all;

architecture wddrnxw of zhglfwhq is
  signal ewemz : time;
  signal e : std_logic_vector(2 to 4);
  signal lztkxrsmc : std_logic;
  signal hls : std_logic_vector(2 to 4);
  signal prva : integer;
  signal kcu : bit_vector(1 downto 0);
  signal ljedxeq : std_logic_vector(0 downto 2);
begin
  ebsacmneku : entity work.hmckkan
    port map (ugodlfzg => ljedxeq, ok => kcu, lgeyof => prva);
  siscuac : entity work.giwi
    port map (vkydjaefdc => hls, csyu => zf, dyh => lztkxrsmc, oj => ljedxeq);
  oktnjdsx : entity work.giwi
    port map (vkydjaefdc => e, csyu => ewemz, dyh => ed, oj => ljedxeq);
end wddrnxw;



-- Seed after: 612252102503844084,14388069477362555709
