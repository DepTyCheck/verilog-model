-- Seed: 12361058262543729356,18332943743717102771

entity mxfmbr is
  port (jrnrrcrzk : in boolean; zeoabqmdz : inout bit_vector(3 to 0));
end mxfmbr;

architecture imgwleziv of mxfmbr is
  
begin
  -- Single-driven assignments
  zeoabqmdz <= (others => '0');
end imgwleziv;

library ieee;
use ieee.std_logic_1164.all;

entity zcgdksebi is
  port (lm : inout time; vhnfrurqpe : buffer time; uvwerdnezf : buffer std_logic_vector(4 downto 1));
end zcgdksebi;

architecture ducqj of zcgdksebi is
  signal imxor : bit_vector(3 to 0);
  signal ovjhzfvquu : boolean;
  signal ysckfmgqd : bit_vector(3 to 0);
  signal i : bit_vector(3 to 0);
  signal ahpsydh : boolean;
begin
  ctbmazvu : entity work.mxfmbr
    port map (jrnrrcrzk => ahpsydh, zeoabqmdz => i);
  erorxae : entity work.mxfmbr
    port map (jrnrrcrzk => ahpsydh, zeoabqmdz => ysckfmgqd);
  yov : entity work.mxfmbr
    port map (jrnrrcrzk => ovjhzfvquu, zeoabqmdz => imxor);
  
  -- Single-driven assignments
  vhnfrurqpe <= 2_3_4.3 ps;
  
  -- Multi-driven assignments
  uvwerdnezf <= uvwerdnezf;
  uvwerdnezf <= ('H', '0', 'H', 'Z');
  uvwerdnezf <= uvwerdnezf;
  uvwerdnezf <= ('0', 'X', 'Z', 'X');
end ducqj;

entity uogakidc is
  port (s : linkage boolean_vector(1 downto 0));
end uogakidc;

library ieee;
use ieee.std_logic_1164.all;

architecture yzcdvgsvh of uogakidc is
  signal ogui : bit_vector(3 to 0);
  signal usjnhqd : boolean;
  signal vtweqlvbx : bit_vector(3 to 0);
  signal ostymrik : boolean;
  signal epqbfmg : std_logic_vector(4 downto 1);
  signal rpsh : time;
  signal terdxagob : time;
  signal gmuwgn : std_logic_vector(4 downto 1);
  signal lbtvognc : time;
  signal gh : time;
begin
  kbxsbgemhz : entity work.zcgdksebi
    port map (lm => gh, vhnfrurqpe => lbtvognc, uvwerdnezf => gmuwgn);
  ljnufgamkz : entity work.zcgdksebi
    port map (lm => terdxagob, vhnfrurqpe => rpsh, uvwerdnezf => epqbfmg);
  ol : entity work.mxfmbr
    port map (jrnrrcrzk => ostymrik, zeoabqmdz => vtweqlvbx);
  su : entity work.mxfmbr
    port map (jrnrrcrzk => usjnhqd, zeoabqmdz => ogui);
  
  -- Single-driven assignments
  ostymrik <= ostymrik;
  usjnhqd <= ostymrik;
  
  -- Multi-driven assignments
  epqbfmg <= gmuwgn;
  gmuwgn <= "1W-Z";
  gmuwgn <= epqbfmg;
end yzcdvgsvh;



-- Seed after: 1480102935276587526,18332943743717102771
