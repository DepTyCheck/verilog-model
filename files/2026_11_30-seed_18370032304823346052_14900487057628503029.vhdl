-- Seed: 18370032304823346052,14900487057628503029

entity hkomze is
  port (xgqhylzdx : linkage integer; q : linkage real; icolgq : buffer integer_vector(3 to 2));
end hkomze;

architecture nqejxgz of hkomze is
  
begin
  -- Single-driven assignments
  icolgq <= (others => 0);
end nqejxgz;

entity kwwr is
  port (cormjxptr : inout time; ldzema : in severity_level; mfmy : in integer; s : buffer real);
end kwwr;

architecture suaafiwik of kwwr is
  signal rofozh : integer_vector(3 to 2);
  signal lkjpxw : integer;
  signal bsw : integer_vector(3 to 2);
  signal wm : real;
  signal nhkgpxtuy : integer;
begin
  mypr : entity work.hkomze
    port map (xgqhylzdx => nhkgpxtuy, q => wm, icolgq => bsw);
  vceuarsjwz : entity work.hkomze
    port map (xgqhylzdx => lkjpxw, q => s, icolgq => rofozh);
  
  -- Single-driven assignments
  cormjxptr <= cormjxptr;
end suaafiwik;

entity dhzjz is
  port (vhlfbbtrve : inout real; eldofluiw : linkage integer; tjopommbsl : in character; lk : out integer);
end dhzjz;

architecture wk of dhzjz is
  signal f : real;
  signal rij : severity_level;
  signal hiuaxrqtvd : time;
  signal c : real;
  signal jiyewtnh : integer;
  signal sfj : severity_level;
  signal bsnqey : time;
  signal vivlfy : integer;
  signal ncnrwigdth : severity_level;
  signal rihpropt : time;
  signal uvtnd : integer_vector(3 to 2);
  signal goduw : real;
  signal epom : integer;
begin
  jiqufhwm : entity work.hkomze
    port map (xgqhylzdx => epom, q => goduw, icolgq => uvtnd);
  glpdlpz : entity work.kwwr
    port map (cormjxptr => rihpropt, ldzema => ncnrwigdth, mfmy => vivlfy, s => vhlfbbtrve);
  zhrrgn : entity work.kwwr
    port map (cormjxptr => bsnqey, ldzema => sfj, mfmy => jiyewtnh, s => c);
  scpwqsuyul : entity work.kwwr
    port map (cormjxptr => hiuaxrqtvd, ldzema => rij, mfmy => lk, s => f);
  
  -- Single-driven assignments
  ncnrwigdth <= ncnrwigdth;
  lk <= lk;
  rij <= ERROR;
end wk;

library ieee;
use ieee.std_logic_1164.all;

entity eavaucr is
  port (t : buffer std_logic_vector(3 to 4); z : inout time; kdaplrkyk : buffer integer_vector(4 to 1); hdaoigg : buffer bit_vector(3 to 1));
end eavaucr;

architecture qvy of eavaucr is
  signal klkloy : real;
  signal slmggiezvu : integer;
  signal q : integer;
  signal olmrtfbu : integer;
  signal babosf : real;
  signal bjanwaaq : integer;
  signal npuccv : character;
  signal m : integer;
  signal exjnmkxct : real;
  signal eq : integer_vector(3 to 2);
  signal updprcw : real;
  signal gqkw : integer;
begin
  uaxxjuvjf : entity work.hkomze
    port map (xgqhylzdx => gqkw, q => updprcw, icolgq => eq);
  usqfldxf : entity work.dhzjz
    port map (vhlfbbtrve => exjnmkxct, eldofluiw => m, tjopommbsl => npuccv, lk => bjanwaaq);
  qrbomr : entity work.dhzjz
    port map (vhlfbbtrve => babosf, eldofluiw => olmrtfbu, tjopommbsl => npuccv, lk => q);
  icfekbnlzh : entity work.hkomze
    port map (xgqhylzdx => slmggiezvu, q => klkloy, icolgq => kdaplrkyk);
  
  -- Single-driven assignments
  z <= 2_4_3_0 us;
  npuccv <= 'c';
  hdaoigg <= (others => '0');
  
  -- Multi-driven assignments
  t <= t;
  t <= ('W', 'W');
  t <= t;
end qvy;



-- Seed after: 16435477865457037612,14900487057628503029
