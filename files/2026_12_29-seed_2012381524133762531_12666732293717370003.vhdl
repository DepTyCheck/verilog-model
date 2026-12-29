-- Seed: 2012381524133762531,12666732293717370003

library ieee;
use ieee.std_logic_1164.all;

entity thq is
  port (xljyt : buffer std_logic);
end thq;

architecture ysdigbg of thq is
  
begin
  
end ysdigbg;

entity yeiyfi is
  port (akbm : linkage boolean_vector(3 downto 1));
end yeiyfi;

library ieee;
use ieee.std_logic_1164.all;

architecture rgjneacilu of yeiyfi is
  signal zhgind : std_logic;
begin
  zwyeqm : entity work.thq
    port map (xljyt => zhgind);
  miwroe : entity work.thq
    port map (xljyt => zhgind);
  
  -- Multi-driven assignments
  zhgind <= zhgind;
  zhgind <= zhgind;
  zhgind <= zhgind;
  zhgind <= 'W';
end rgjneacilu;

library ieee;
use ieee.std_logic_1164.all;

entity iw is
  port (oy : linkage std_logic; fk : buffer integer; sj : linkage character);
end iw;

library ieee;
use ieee.std_logic_1164.all;

architecture q of iw is
  signal llgtmptrgs : boolean_vector(3 downto 1);
  signal lkzfkqsxc : std_logic;
  signal lwem : boolean_vector(3 downto 1);
begin
  iynt : entity work.yeiyfi
    port map (akbm => lwem);
  tfmwtia : entity work.thq
    port map (xljyt => lkzfkqsxc);
  ijfqcl : entity work.yeiyfi
    port map (akbm => llgtmptrgs);
  
  -- Single-driven assignments
  fk <= 3_4_3_2;
  
  -- Multi-driven assignments
  lkzfkqsxc <= lkzfkqsxc;
  lkzfkqsxc <= lkzfkqsxc;
end q;



-- Seed after: 12457053207895002899,12666732293717370003
