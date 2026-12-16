-- Seed: 1998130193055182774,10850445930471280403

entity piph is
  port (udi : buffer integer; kmh : out time);
end piph;

architecture rbm of piph is
  
begin
  -- Single-driven assignments
  udi <= 1411;
  kmh <= 31014.0104 fs;
end rbm;

library ieee;
use ieee.std_logic_1164.all;

entity eqjncgfcs is
  port (cgzhgprvd : in time; pbmmkbb : inout std_logic; fiaykk : in boolean_vector(0 to 3); dgd : inout std_logic);
end eqjncgfcs;

architecture mvzglyv of eqjncgfcs is
  signal exofzh : time;
  signal zihxmtgkf : integer;
  signal uqlwwssf : time;
  signal izgsfsta : integer;
  signal atohdnfx : time;
  signal ukkvafs : integer;
  signal dethoxvwo : time;
  signal tfrddo : integer;
begin
  hzcdhxpnjx : entity work.piph
    port map (udi => tfrddo, kmh => dethoxvwo);
  lxtzivqy : entity work.piph
    port map (udi => ukkvafs, kmh => atohdnfx);
  bxgn : entity work.piph
    port map (udi => izgsfsta, kmh => uqlwwssf);
  nmjvbpvwb : entity work.piph
    port map (udi => zihxmtgkf, kmh => exofzh);
  
  -- Multi-driven assignments
  dgd <= dgd;
  dgd <= dgd;
  dgd <= 'U';
  dgd <= 'L';
end mvzglyv;

library ieee;
use ieee.std_logic_1164.all;

entity zc is
  port (idyzxb : inout std_logic);
end zc;

architecture swplxn of zc is
  signal hkc : time;
  signal jtxi : integer;
  signal aafxfqz : time;
  signal vofcfc : integer;
begin
  kymsvuny : entity work.piph
    port map (udi => vofcfc, kmh => aafxfqz);
  skncjuty : entity work.piph
    port map (udi => jtxi, kmh => hkc);
  
  -- Multi-driven assignments
  idyzxb <= idyzxb;
  idyzxb <= 'U';
  idyzxb <= 'W';
end swplxn;



-- Seed after: 2524491863649462214,10850445930471280403
