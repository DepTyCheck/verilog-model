-- Seed: 16650349975256831300,14000770986744136287

library ieee;
use ieee.std_logic_1164.all;

entity td is
  port (ljzsxn : out time; yusswann : in time; ky : in std_logic_vector(4 downto 0); kywyzbbk : in real);
end td;

architecture wb of td is
  
begin
  -- Single-driven assignments
  ljzsxn <= yusswann;
end wb;

library ieee;
use ieee.std_logic_1164.all;

entity xj is
  port (ojktybbo : buffer std_logic_vector(2 downto 2); lowxqnlxaw : in character);
end xj;

library ieee;
use ieee.std_logic_1164.all;

architecture cblerfd of xj is
  signal t : real;
  signal wb : std_logic_vector(4 downto 0);
  signal mim : time;
  signal nbbofpz : time;
  signal pxtyfd : real;
  signal aadfjwfd : std_logic_vector(4 downto 0);
  signal o : time;
  signal kwlwip : time;
begin
  decceobyjo : entity work.td
    port map (ljzsxn => kwlwip, yusswann => o, ky => aadfjwfd, kywyzbbk => pxtyfd);
  hqzmfl : entity work.td
    port map (ljzsxn => nbbofpz, yusswann => mim, ky => wb, kywyzbbk => t);
end cblerfd;

library ieee;
use ieee.std_logic_1164.all;

entity qikhtsc is
  port (asfmwyvesj : out std_logic);
end qikhtsc;

library ieee;
use ieee.std_logic_1164.all;

architecture jzmc of qikhtsc is
  signal pybqg : real;
  signal tifu : std_logic_vector(4 downto 0);
  signal ulseqs : time;
  signal voyeies : time;
  signal dwe : character;
  signal xsqbapkzmi : std_logic_vector(2 downto 2);
begin
  yzvwxj : entity work.xj
    port map (ojktybbo => xsqbapkzmi, lowxqnlxaw => dwe);
  gen : entity work.td
    port map (ljzsxn => voyeies, yusswann => ulseqs, ky => tifu, kywyzbbk => pybqg);
  r : entity work.xj
    port map (ojktybbo => xsqbapkzmi, lowxqnlxaw => dwe);
  
  -- Multi-driven assignments
  asfmwyvesj <= 'X';
  asfmwyvesj <= asfmwyvesj;
  tifu <= tifu;
end jzmc;



-- Seed after: 14156680815268974140,14000770986744136287
