-- Seed: 3929699946467610177,4483133019030050441

library ieee;
use ieee.std_logic_1164.all;

entity lgm is
  port (wdf : in time; pbyaobjzr : in std_logic; ny : in integer; zpste : buffer std_logic);
end lgm;

architecture qwunx of lgm is
  
begin
  -- Multi-driven assignments
  zpste <= 'X';
  zpste <= zpste;
  zpste <= zpste;
end qwunx;

library ieee;
use ieee.std_logic_1164.all;

entity ziycr is
  port (cbjl : out real; o : in boolean; fvj : linkage std_logic_vector(4 downto 4));
end ziycr;

library ieee;
use ieee.std_logic_1164.all;

architecture ihv of ziycr is
  signal yqucfam : integer;
  signal za : time;
  signal olwcw : std_logic;
  signal bp : std_logic;
  signal pxfdmzic : std_logic;
  signal uapeay : integer;
  signal xjka : std_logic;
  signal tgwitdf : time;
begin
  bslcxk : entity work.lgm
    port map (wdf => tgwitdf, pbyaobjzr => xjka, ny => uapeay, zpste => pxfdmzic);
  ngeetxkmb : entity work.lgm
    port map (wdf => tgwitdf, pbyaobjzr => bp, ny => uapeay, zpste => olwcw);
  tsuja : entity work.lgm
    port map (wdf => za, pbyaobjzr => xjka, ny => yqucfam, zpste => xjka);
  
  -- Single-driven assignments
  cbjl <= cbjl;
  za <= za;
  uapeay <= 2#1_0_1_0_1#;
  tgwitdf <= za;
end ihv;



-- Seed after: 5966985062957031201,4483133019030050441
