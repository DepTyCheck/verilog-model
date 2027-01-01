-- Seed: 17492178472333841176,3863183390627224675

entity apnnsynf is
  port (uolenjh : in integer; s : linkage real_vector(2 downto 2));
end apnnsynf;

architecture pb of apnnsynf is
  
begin
  
end pb;

entity lywaqb is
  port (blaomtr : in integer; tpjvgjjxd : linkage boolean; tpk : linkage boolean_vector(0 to 3); zhcmptqd : out string(3 downto 2));
end lywaqb;

architecture zjsb of lywaqb is
  signal rtffnp : real_vector(2 downto 2);
  signal iuwxlfvw : real_vector(2 downto 2);
  signal ksv : real_vector(2 downto 2);
  signal rxsccge : real_vector(2 downto 2);
begin
  xqnzvvzlq : entity work.apnnsynf
    port map (uolenjh => blaomtr, s => rxsccge);
  dbozewbc : entity work.apnnsynf
    port map (uolenjh => blaomtr, s => ksv);
  wdnowm : entity work.apnnsynf
    port map (uolenjh => blaomtr, s => iuwxlfvw);
  mmerjbbgs : entity work.apnnsynf
    port map (uolenjh => blaomtr, s => rtffnp);
  
  -- Single-driven assignments
  zhcmptqd <= ('v', 'k');
end zjsb;

library ieee;
use ieee.std_logic_1164.all;

entity atzjzhbo is
  port (biknplvx : in std_logic_vector(0 downto 3));
end atzjzhbo;

architecture ql of atzjzhbo is
  signal usae : real_vector(2 downto 2);
  signal uaenyfbyp : integer;
  signal qydpdnaeh : string(3 downto 2);
  signal sjtbzwzm : boolean_vector(0 to 3);
  signal pnwl : boolean;
  signal ccguct : string(3 downto 2);
  signal zjnsm : boolean_vector(0 to 3);
  signal i : boolean;
  signal jguosa : integer;
  signal jsrlc : real_vector(2 downto 2);
  signal ttmrlwa : integer;
begin
  cwwpfvenbv : entity work.apnnsynf
    port map (uolenjh => ttmrlwa, s => jsrlc);
  ont : entity work.lywaqb
    port map (blaomtr => jguosa, tpjvgjjxd => i, tpk => zjnsm, zhcmptqd => ccguct);
  khgziuzaf : entity work.lywaqb
    port map (blaomtr => jguosa, tpjvgjjxd => pnwl, tpk => sjtbzwzm, zhcmptqd => qydpdnaeh);
  tmdar : entity work.apnnsynf
    port map (uolenjh => uaenyfbyp, s => usae);
end ql;

library ieee;
use ieee.std_logic_1164.all;

entity am is
  port (ejhoweaz : in real; dw : out std_logic_vector(0 downto 3); rrjssf : out std_logic_vector(2 downto 1); fl : buffer integer_vector(4 downto 1));
end am;

architecture bwphvt of am is
  signal mzp : string(3 downto 2);
  signal eiwflfkbfz : boolean_vector(0 to 3);
  signal tbw : boolean;
  signal ar : string(3 downto 2);
  signal ppummkan : boolean_vector(0 to 3);
  signal f : boolean;
  signal txt : real_vector(2 downto 2);
  signal glcxbeicee : integer;
  signal wrfhtf : real_vector(2 downto 2);
  signal cmsbh : integer;
begin
  iofnrd : entity work.apnnsynf
    port map (uolenjh => cmsbh, s => wrfhtf);
  vklqry : entity work.apnnsynf
    port map (uolenjh => glcxbeicee, s => txt);
  dejb : entity work.lywaqb
    port map (blaomtr => cmsbh, tpjvgjjxd => f, tpk => ppummkan, zhcmptqd => ar);
  relgws : entity work.lywaqb
    port map (blaomtr => glcxbeicee, tpjvgjjxd => tbw, tpk => eiwflfkbfz, zhcmptqd => mzp);
  
  -- Single-driven assignments
  cmsbh <= cmsbh;
  
  -- Multi-driven assignments
  rrjssf <= ('X', 'L');
  rrjssf <= rrjssf;
  rrjssf <= "1H";
  dw <= dw;
end bwphvt;



-- Seed after: 14584690574791326607,3863183390627224675
