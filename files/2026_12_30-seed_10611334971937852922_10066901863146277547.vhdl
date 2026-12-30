-- Seed: 10611334971937852922,10066901863146277547

entity mxgxxx is
  port (j : out boolean_vector(0 downto 1); fnrategf : out time_vector(0 to 3));
end mxgxxx;

architecture ymzq of mxgxxx is
  
begin
  -- Single-driven assignments
  fnrategf <= (0_4_2_0 ps, 1 hr, 1 min, 1 hr);
end ymzq;

entity rxxzda is
  port (dwmdxfhsmy : buffer real; adruf : inout severity_level);
end rxxzda;

architecture wzhnai of rxxzda is
  signal ol : time_vector(0 to 3);
  signal s : boolean_vector(0 downto 1);
  signal rv : time_vector(0 to 3);
  signal mxrikg : boolean_vector(0 downto 1);
  signal xkwinirife : time_vector(0 to 3);
  signal pepoo : boolean_vector(0 downto 1);
  signal kdq : time_vector(0 to 3);
  signal xcga : boolean_vector(0 downto 1);
begin
  acaryx : entity work.mxgxxx
    port map (j => xcga, fnrategf => kdq);
  iaqswuebg : entity work.mxgxxx
    port map (j => pepoo, fnrategf => xkwinirife);
  owdhctbnd : entity work.mxgxxx
    port map (j => mxrikg, fnrategf => rv);
  kyffnc : entity work.mxgxxx
    port map (j => s, fnrategf => ol);
  
  -- Single-driven assignments
  dwmdxfhsmy <= dwmdxfhsmy;
  adruf <= WARNING;
end wzhnai;

entity klztgdfa is
  port (xj : buffer bit; plgb : out severity_level; wkhaaoots : out integer);
end klztgdfa;

architecture hqqb of klztgdfa is
  signal fgkhkrwmgz : time_vector(0 to 3);
  signal wavepzokms : boolean_vector(0 downto 1);
  signal qystqapkkg : severity_level;
  signal xzigrkfw : real;
  signal fpmud : time_vector(0 to 3);
  signal jqr : boolean_vector(0 downto 1);
  signal uxmr : severity_level;
  signal bou : real;
begin
  ypullq : entity work.rxxzda
    port map (dwmdxfhsmy => bou, adruf => uxmr);
  bkxqmx : entity work.mxgxxx
    port map (j => jqr, fnrategf => fpmud);
  etbgkhy : entity work.rxxzda
    port map (dwmdxfhsmy => xzigrkfw, adruf => qystqapkkg);
  cje : entity work.mxgxxx
    port map (j => wavepzokms, fnrategf => fgkhkrwmgz);
end hqqb;

entity rzs is
  port (ntah : in severity_level; fvdkrwygu : buffer real);
end rzs;

architecture ugffcmzdwm of rzs is
  signal ekel : severity_level;
  signal yvbdpevz : time_vector(0 to 3);
  signal muatflvnot : boolean_vector(0 downto 1);
  signal plzzadoyw : integer;
  signal xqldwxbhbk : severity_level;
  signal kevajblgr : bit;
  signal piaccc : time_vector(0 to 3);
  signal epaibxly : boolean_vector(0 downto 1);
begin
  fmxhpyhieu : entity work.mxgxxx
    port map (j => epaibxly, fnrategf => piaccc);
  yfva : entity work.klztgdfa
    port map (xj => kevajblgr, plgb => xqldwxbhbk, wkhaaoots => plzzadoyw);
  yifchnq : entity work.mxgxxx
    port map (j => muatflvnot, fnrategf => yvbdpevz);
  mahko : entity work.rxxzda
    port map (dwmdxfhsmy => fvdkrwygu, adruf => ekel);
end ugffcmzdwm;



-- Seed after: 12915505669372088924,10066901863146277547
