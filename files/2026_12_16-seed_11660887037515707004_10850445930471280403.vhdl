-- Seed: 11660887037515707004,10850445930471280403

entity l is
  port (e : linkage string(3 downto 5); geoparbi : buffer integer; vx : linkage bit_vector(1 downto 1); bktz : in time_vector(4 downto 3));
end l;

architecture alkojyh of l is
  
begin
  
end alkojyh;

entity nj is
  port (tqlngyaa : buffer integer; dcttjcu : out severity_level; hharkaavmn : linkage severity_level; tt : inout integer);
end nj;

architecture buwogfcruj of nj is
  signal mifqiwsp : bit_vector(1 downto 1);
  signal effv : string(3 downto 5);
  signal rkogxr : time_vector(4 downto 3);
  signal woykbcb : bit_vector(1 downto 1);
  signal lgvkqw : integer;
  signal gm : string(3 downto 5);
  signal vjurnkmnrb : time_vector(4 downto 3);
  signal tjpoo : bit_vector(1 downto 1);
  signal gvcjuyg : string(3 downto 5);
  signal cfiqtqm : time_vector(4 downto 3);
  signal xvqrdvfqfg : bit_vector(1 downto 1);
  signal sz : integer;
  signal aswppdyaqu : string(3 downto 5);
begin
  dagqbacnx : entity work.l
    port map (e => aswppdyaqu, geoparbi => sz, vx => xvqrdvfqfg, bktz => cfiqtqm);
  ftvqae : entity work.l
    port map (e => gvcjuyg, geoparbi => tt, vx => tjpoo, bktz => vjurnkmnrb);
  qlh : entity work.l
    port map (e => gm, geoparbi => lgvkqw, vx => woykbcb, bktz => rkogxr);
  glutnce : entity work.l
    port map (e => effv, geoparbi => tqlngyaa, vx => mifqiwsp, bktz => cfiqtqm);
  
  -- Single-driven assignments
  dcttjcu <= ERROR;
  vjurnkmnrb <= cfiqtqm;
  cfiqtqm <= cfiqtqm;
end buwogfcruj;



-- Seed after: 16282901087021515742,10850445930471280403
