-- Seed: 2781802668724073953,7238686350823622105

entity rmfsjamw is
  port (oxangdy : out string(5 to 4); iogwnvswu : in integer);
end rmfsjamw;

architecture i of rmfsjamw is
  
begin
  -- Single-driven assignments
  oxangdy <= (others => ' ');
end i;

library ieee;
use ieee.std_logic_1164.all;

entity asj is
  port (snuysj : linkage character; qmqwylinxn : linkage std_logic; zsobcu : in std_logic; kzremvgzi : in boolean);
end asj;

architecture jrgtkm of asj is
  signal sbvjeosbnm : integer;
  signal djtezvwszg : string(5 to 4);
  signal ku : integer;
  signal zgounu : string(5 to 4);
begin
  mxv : entity work.rmfsjamw
    port map (oxangdy => zgounu, iogwnvswu => ku);
  csy : entity work.rmfsjamw
    port map (oxangdy => djtezvwszg, iogwnvswu => sbvjeosbnm);
end jrgtkm;

entity qjkjleguaz is
  port (ghhmncsh : out string(1 to 1); otpveznl : buffer time; yqrgswwwl : buffer boolean);
end qjkjleguaz;

library ieee;
use ieee.std_logic_1164.all;

architecture nmaw of qjkjleguaz is
  signal cgtjk : boolean;
  signal wdywslvowy : std_logic;
  signal b : character;
  signal s : integer;
  signal ahdh : string(5 to 4);
  signal sxcof : string(5 to 4);
  signal wodnzoki : integer;
  signal fookzphg : string(5 to 4);
begin
  cuelvry : entity work.rmfsjamw
    port map (oxangdy => fookzphg, iogwnvswu => wodnzoki);
  fkemfgvn : entity work.rmfsjamw
    port map (oxangdy => sxcof, iogwnvswu => wodnzoki);
  rkw : entity work.rmfsjamw
    port map (oxangdy => ahdh, iogwnvswu => s);
  vrncdxgruk : entity work.asj
    port map (snuysj => b, qmqwylinxn => wdywslvowy, zsobcu => wdywslvowy, kzremvgzi => cgtjk);
  
  -- Multi-driven assignments
  wdywslvowy <= wdywslvowy;
  wdywslvowy <= wdywslvowy;
  wdywslvowy <= wdywslvowy;
end nmaw;



-- Seed after: 2277294394441398209,7238686350823622105
