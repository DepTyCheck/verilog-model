-- Seed: 3384848822526001922,2259663154338362583

library ieee;
use ieee.std_logic_1164.all;

entity oprowu is
  port (yfz : inout std_logic_vector(3 downto 3); gkor : in character; nti : buffer std_logic);
end oprowu;

architecture nv of oprowu is
  
begin
  -- Multi-driven assignments
  nti <= nti;
  yfz <= yfz;
  yfz <= "1";
end nv;

entity sbootxch is
  port (qxl : out integer; vmq : out integer);
end sbootxch;

library ieee;
use ieee.std_logic_1164.all;

architecture dipoi of sbootxch is
  signal swdskewjr : character;
  signal wpxly : character;
  signal f : std_logic;
  signal sfmeejgd : character;
  signal uandxla : std_logic_vector(3 downto 3);
begin
  ivwm : entity work.oprowu
    port map (yfz => uandxla, gkor => sfmeejgd, nti => f);
  gdktyah : entity work.oprowu
    port map (yfz => uandxla, gkor => wpxly, nti => f);
  nqoblinrl : entity work.oprowu
    port map (yfz => uandxla, gkor => swdskewjr, nti => f);
  
  -- Single-driven assignments
  vmq <= 16#6_8#;
  wpxly <= wpxly;
  sfmeejgd <= 'j';
  qxl <= qxl;
end dipoi;



-- Seed after: 1938493300643175484,2259663154338362583
