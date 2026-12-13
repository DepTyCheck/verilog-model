-- Seed: 455163752458461436,5146137579538277371

entity bia is
  port (mouv : buffer real; ntzglsf : linkage real_vector(3 downto 4); coekm : out time; xuybynlxj : in time);
end bia;

architecture zdwhtc of bia is
  
begin
  -- Single-driven assignments
  coekm <= xuybynlxj;
end zdwhtc;

entity htjyavpg is
  port (bxncrxqml : out integer_vector(3 to 2));
end htjyavpg;

architecture vsdbsoll of htjyavpg is
  signal mopdcraksv : time;
  signal pwne : time;
  signal rvrp : real_vector(3 downto 4);
  signal tli : real;
  signal wvozfsg : real_vector(3 downto 4);
  signal ombib : real;
  signal orl : time;
  signal te : time;
  signal ladct : real_vector(3 downto 4);
  signal q : real;
begin
  dhhsxov : entity work.bia
    port map (mouv => q, ntzglsf => ladct, coekm => te, xuybynlxj => orl);
  xxrdcno : entity work.bia
    port map (mouv => ombib, ntzglsf => wvozfsg, coekm => orl, xuybynlxj => orl);
  jybvgj : entity work.bia
    port map (mouv => tli, ntzglsf => rvrp, coekm => pwne, xuybynlxj => mopdcraksv);
end vsdbsoll;

entity xedln is
  port (rzgfpiplbe : buffer integer);
end xedln;

architecture vlzr of xedln is
  signal jn : time;
  signal s : time;
  signal m : real_vector(3 downto 4);
  signal ktwkh : real;
  signal hvvov : integer_vector(3 to 2);
  signal b : time;
  signal vatinwmi : time;
  signal ecsvx : real_vector(3 downto 4);
  signal ayxauvad : real;
  signal uafxwnzweq : time;
  signal cohjjy : time;
  signal rmmmrreuz : real_vector(3 downto 4);
  signal lhcil : real;
begin
  hj : entity work.bia
    port map (mouv => lhcil, ntzglsf => rmmmrreuz, coekm => cohjjy, xuybynlxj => uafxwnzweq);
  osh : entity work.bia
    port map (mouv => ayxauvad, ntzglsf => ecsvx, coekm => vatinwmi, xuybynlxj => b);
  u : entity work.htjyavpg
    port map (bxncrxqml => hvvov);
  otbe : entity work.bia
    port map (mouv => ktwkh, ntzglsf => m, coekm => s, xuybynlxj => jn);
  
  -- Single-driven assignments
  uafxwnzweq <= uafxwnzweq;
end vlzr;

entity rlyzzcbz is
  port (lqugzokbq : inout integer; eroinw : linkage character);
end rlyzzcbz;

architecture s of rlyzzcbz is
  
begin
  yahz : entity work.xedln
    port map (rzgfpiplbe => lqugzokbq);
end s;



-- Seed after: 9651446793476518712,5146137579538277371
