-- Seed: 18086617699819392413,10066901863146277547

entity qxxpyyw is
  port (hugrbezwki : in integer; dktfecqg : linkage real_vector(4 to 1));
end qxxpyyw;

architecture zgfi of qxxpyyw is
  
begin
  
end zgfi;

entity r is
  port (m : in integer; ida : in real_vector(1 downto 2); xoikjoknl : buffer real);
end r;

architecture ej of r is
  signal kkg : real_vector(4 to 1);
  signal thtjenf : real_vector(4 to 1);
  signal f : real_vector(4 to 1);
  signal rrk : integer;
  signal l : real_vector(4 to 1);
  signal xejslklu : integer;
begin
  fhjdtcv : entity work.qxxpyyw
    port map (hugrbezwki => xejslklu, dktfecqg => l);
  spyhxgl : entity work.qxxpyyw
    port map (hugrbezwki => rrk, dktfecqg => f);
  shxqver : entity work.qxxpyyw
    port map (hugrbezwki => rrk, dktfecqg => thtjenf);
  oawyjwnae : entity work.qxxpyyw
    port map (hugrbezwki => m, dktfecqg => kkg);
end ej;

library ieee;
use ieee.std_logic_1164.all;

entity xtckvqg is
  port (jww : in time; jw : linkage time_vector(0 to 4); ogbzimux : buffer std_logic_vector(2 to 2));
end xtckvqg;

architecture ftnpeokx of xtckvqg is
  signal ezosnaiwbf : real;
  signal rkjqmkzi : real_vector(1 downto 2);
  signal yvhswt : integer;
  signal tg : real_vector(4 to 1);
  signal wlsrajgx : integer;
  signal udsiin : real;
  signal v : real_vector(4 to 1);
  signal du : integer;
begin
  ivlirmu : entity work.r
    port map (m => du, ida => v, xoikjoknl => udsiin);
  mgb : entity work.qxxpyyw
    port map (hugrbezwki => wlsrajgx, dktfecqg => v);
  oejhhgo : entity work.qxxpyyw
    port map (hugrbezwki => du, dktfecqg => tg);
  djcupurmkl : entity work.r
    port map (m => yvhswt, ida => rkjqmkzi, xoikjoknl => ezosnaiwbf);
  
  -- Single-driven assignments
  du <= 422;
  yvhswt <= 16#7A4A#;
  rkjqmkzi <= (others => 0.0);
  wlsrajgx <= 1_1_1;
  
  -- Multi-driven assignments
  ogbzimux <= (others => '0');
end ftnpeokx;



-- Seed after: 5573136087976949600,10066901863146277547
