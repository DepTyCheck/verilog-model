-- Seed: 11757787918582632588,413211961850910359

entity x is
  port (th : in integer_vector(0 downto 3));
end x;

architecture ficbzkhwqr of x is
  
begin
  
end ficbzkhwqr;

entity idxsl is
  port (jfgwu : inout integer);
end idxsl;

architecture maquiu of idxsl is
  signal xpuag : integer_vector(0 downto 3);
begin
  zvfe : entity work.x
    port map (th => xpuag);
  lqqkpzuaob : entity work.x
    port map (th => xpuag);
  rmmqriir : entity work.x
    port map (th => xpuag);
  
  -- Single-driven assignments
  jfgwu <= jfgwu;
  xpuag <= xpuag;
end maquiu;

entity osqusv is
  port (eqsxde : buffer character; qohsiaf : out integer; gd : linkage integer);
end osqusv;

architecture kihgnagmc of osqusv is
  signal vssdajhpne : integer;
  signal ptbimdzygy : integer_vector(0 downto 3);
begin
  nz : entity work.x
    port map (th => ptbimdzygy);
  ftlgl : entity work.x
    port map (th => ptbimdzygy);
  kfymhtygx : entity work.idxsl
    port map (jfgwu => vssdajhpne);
  
  -- Single-driven assignments
  ptbimdzygy <= (others => 0);
  qohsiaf <= 8#2_6_6_4#;
end kihgnagmc;



-- Seed after: 14345926439679605022,413211961850910359
