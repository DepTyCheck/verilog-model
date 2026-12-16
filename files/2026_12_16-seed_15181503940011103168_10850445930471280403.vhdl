-- Seed: 15181503940011103168,10850445930471280403

library ieee;
use ieee.std_logic_1164.all;

entity yalt is
  port (skf : linkage integer; djgnfjbl : inout std_logic_vector(1 downto 1); mtxgqw : inout time_vector(2 downto 2));
end yalt;

architecture dfajfurdtn of yalt is
  
begin
  -- Single-driven assignments
  mtxgqw <= (others => 1 hr);
  
  -- Multi-driven assignments
  djgnfjbl <= djgnfjbl;
  djgnfjbl <= "0";
  djgnfjbl <= (others => '0');
end dfajfurdtn;

entity n is
  port (lvgbh : in time; tuscsxnn : buffer integer_vector(3 downto 2));
end n;

library ieee;
use ieee.std_logic_1164.all;

architecture lcdk of n is
  signal ggpvzomv : time_vector(2 downto 2);
  signal bdmdtfgjwq : std_logic_vector(1 downto 1);
  signal ejhx : integer;
  signal exwmthz : time_vector(2 downto 2);
  signal tskfxonq : std_logic_vector(1 downto 1);
  signal gtfzpzsq : integer;
  signal zfvf : time_vector(2 downto 2);
  signal gush : std_logic_vector(1 downto 1);
  signal oju : integer;
begin
  zmlpg : entity work.yalt
    port map (skf => oju, djgnfjbl => gush, mtxgqw => zfvf);
  lpj : entity work.yalt
    port map (skf => gtfzpzsq, djgnfjbl => tskfxonq, mtxgqw => exwmthz);
  ybyewlkhrw : entity work.yalt
    port map (skf => ejhx, djgnfjbl => bdmdtfgjwq, mtxgqw => ggpvzomv);
  
  -- Single-driven assignments
  tuscsxnn <= (1_4, 2#011#);
  
  -- Multi-driven assignments
  gush <= gush;
  tskfxonq <= (others => '0');
  tskfxonq <= (others => 'L');
  gush <= (others => 'H');
end lcdk;



-- Seed after: 432978501899016867,10850445930471280403
