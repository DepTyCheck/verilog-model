-- Seed: 6618329187910804490,15332573895350793837

library ieee;
use ieee.std_logic_1164.all;

entity blkzh is
  port ( gxvwtjtyts : out std_logic_vector(2 downto 0)
  ; zgg : out std_logic_vector(0 to 1)
  ; naupnoa : linkage std_logic_vector(3 to 1)
  ; jigh : out std_logic
  );
end blkzh;

architecture ongax of blkzh is
  
begin
  -- Multi-driven assignments
  jigh <= jigh;
  jigh <= 'Z';
  jigh <= 'X';
  jigh <= '1';
end ongax;

entity zvsuwuqexr is
  port (sbqmalcg : buffer integer);
end zvsuwuqexr;

library ieee;
use ieee.std_logic_1164.all;

architecture ehvasb of zvsuwuqexr is
  signal pjldkol : std_logic_vector(0 to 1);
  signal bajicyya : std_logic_vector(2 downto 0);
  signal qaoblvrzt : std_logic_vector(3 to 1);
  signal kkwgyxyhjg : std_logic_vector(2 downto 0);
  signal ggxrxvsnny : std_logic_vector(2 downto 0);
  signal e : std_logic;
  signal qxi : std_logic_vector(3 to 1);
  signal xctvytguf : std_logic_vector(0 to 1);
  signal tpbdxtyc : std_logic_vector(2 downto 0);
begin
  svaxtar : entity work.blkzh
    port map (gxvwtjtyts => tpbdxtyc, zgg => xctvytguf, naupnoa => qxi, jigh => e);
  q : entity work.blkzh
    port map (gxvwtjtyts => ggxrxvsnny, zgg => xctvytguf, naupnoa => qxi, jigh => e);
  bt : entity work.blkzh
    port map (gxvwtjtyts => kkwgyxyhjg, zgg => xctvytguf, naupnoa => qaoblvrzt, jigh => e);
  hwxoyqnugg : entity work.blkzh
    port map (gxvwtjtyts => bajicyya, zgg => pjldkol, naupnoa => qxi, jigh => e);
  
  -- Multi-driven assignments
  tpbdxtyc <= ('U', '-', '1');
  tpbdxtyc <= tpbdxtyc;
  bajicyya <= kkwgyxyhjg;
  xctvytguf <= ('Z', 'W');
end ehvasb;

entity ugwsw is
  port (i : out string(3 to 4));
end ugwsw;

library ieee;
use ieee.std_logic_1164.all;

architecture siymkjlmus of ugwsw is
  signal vuzerjwets : integer;
  signal wubokbzeo : std_logic;
  signal xdhxuvxvl : std_logic_vector(3 to 1);
  signal lcqpusplt : std_logic_vector(0 to 1);
  signal hmo : std_logic_vector(2 downto 0);
  signal banudwj : integer;
begin
  lenssfxjat : entity work.zvsuwuqexr
    port map (sbqmalcg => banudwj);
  jjssym : entity work.blkzh
    port map (gxvwtjtyts => hmo, zgg => lcqpusplt, naupnoa => xdhxuvxvl, jigh => wubokbzeo);
  x : entity work.zvsuwuqexr
    port map (sbqmalcg => vuzerjwets);
  
  -- Single-driven assignments
  i <= ('s', 'v');
  
  -- Multi-driven assignments
  hmo <= ('-', '-', '-');
  xdhxuvxvl <= xdhxuvxvl;
  hmo <= "H11";
end siymkjlmus;



-- Seed after: 16055546407512733779,15332573895350793837
