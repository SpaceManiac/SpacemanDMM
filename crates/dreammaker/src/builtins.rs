//! BYOND built-in types, procs, and vars.

use crate::Location;
use crate::ast::Ident;
use crate::constants::Constant;
use crate::docs::{BuiltinDocs, DocCollection};
use crate::objtree::ObjectTreeBuilder;
use crate::preprocessor::{Define, DefineMap};

const DM_VERSION: i32 = 516;
const DM_BUILD: i32 = 1666;

/// Register BYOND builtin macros to the given define map.
pub fn default_defines(defines: &mut DefineMap) {
    use crate::lexer::Token::{self, *};
    let location = Location::BUILTINS;

    // #define EXCEPTION(value) new /exception(value)
    defines.insert(
        ident!("EXCEPTION"),
        Define {
            location,
            params: vec![ident!("value")],
            variadic: false,
            subst: vec![
                Ident(ident!("new"), true),
                Token![/],
                Ident(ident!("exception"), false),
                Token!['('],
                Ident(ident!("value"), false),
                Token![')'],
            ],
            docs: Default::default(),
        },
    );

    // #define ASSERT(expression) if (!(expression)) { CRASH("[__FILE__]:[__LINE__]:Assertion Failed: [#X]") }
    defines.insert(
        ident!("ASSERT"),
        Define {
            location,
            params: vec![ident!("expression")],
            variadic: false,
            subst: vec![
                Ident(ident!("if"), true),
                Token!['('],
                Token![!],
                Token!['('],
                Ident(ident!("expression"), false),
                Token![')'],
                Token![')'],
                Token!['{'],
                Ident(ident!("CRASH"), false),
                Token!['('],
                InterpStringBegin(ident!("")),
                Ident(ident!("__FILE__"), false),
                InterpStringPart(ident!(":")),
                Ident(ident!("__LINE__"), false),
                InterpStringPart(ident!(":Assertion Failed: ")),
                Token![#],
                Ident(ident!("expression"), false),
                InterpStringEnd(ident!("")),
                Token![')'],
                Token!['}'],
            ],
            docs: Default::default(),
        },
    );

    // constants
    fn constants(defines: &mut DefineMap, values: &[(&'static str, [Token; 1])]) {
        for &(name, ref value) in values {
            let previous = defines.insert(
                crate::ast::Ident::from_static(name),
                Define::constant(Location::BUILTINS, value.to_vec()),
            );
            assert!(previous.is_none(), "redefined: {}", name);
        }
    }
    macro_rules! c {
        ($($i:ident = $($x:expr),*;)*) => {
            constants(defines, &[
                $((stringify!($i), [$($x,)*]),)*
            ]);
        }
    }
    c! {
        DM_VERSION = Int(DM_VERSION);
        DM_BUILD = Int(DM_BUILD);
        SPACEMAN_DMM = Int(1);

        FALSE = Int(0);
        TRUE = Int(1);

        // eye and sight
        SEEINVIS = Int(2);
        SEEMOBS = Int(4);
        SEEOBJS = Int(8);
        SEETURFS = Int(16);

        // gliding
        NO_STEPS = Int(0);
        FORWARD_STEPS = Int(1);
        SLIDE_STEPS = Int(2);
        SYNC_STEPS = Int(3);

        // appearance_flags
        LONG_GLIDE = Int(1);
        RESET_COLOR = Int(2);
        RESET_ALPHA = Int(4);
        RESET_TRANSFORM = Int(8);
        NO_CLIENT_COLOR = Int(16);
        KEEP_TOGETHER = Int(32);
        KEEP_APART = Int(64);
        PLANE_MASTER = Int(128);
        TILE_BOUND = Int(256);
        PIXEL_SCALE = Int(512);
        PASS_MOUSE = Int(1024);
        TILE_MOVER = Int(2048); // 514

        CONTROL_FREAK_ALL = Int(1);
        CONTROL_FREAK_SKIN = Int(2);
        CONTROL_FREAK_MACROS = Int(4);

        // icons
        ICON_ADD = Int(0);
        ICON_SUBTRACT = Int(1);
        ICON_MULTIPLY = Int(2);
        ICON_OVERLAY = Int(3);
        ICON_AND = Int(4);
        ICON_OR = Int(5);
        ICON_UNDERLAY = Int(6);

        // matrix
        MATRIX_COPY = Int(0);
        MATRIX_MULTIPLY = Int(1);
        MATRIX_ADD = Int(2);
        MATRIX_SUBTRACT = Int(3);
        MATRIX_INVERT = Int(4);
        MATRIX_ROTATE = Int(5);
        MATRIX_SCALE = Int(6);
        MATRIX_TRANSLATE = Int(7);
        MATRIX_INTERPOLATE = Int(8);
        MATRIX_MODIFY = Int(128);

        // animation easing
        LINEAR_EASING = Int(0);
        SINE_EASING = Int(1);
        CIRCULAR_EASING = Int(2);
        CUBIC_EASING = Int(3);
        BOUNCE_EASING = Int(4);
        ELASTIC_EASING = Int(5);
        BACK_EASING = Int(6);
        QUAD_EASING = Int(7);
        JUMP_EASING = Int(8); // 513
        EASE_IN = Int(64);
        EASE_OUT = Int(128);

        // animation flags
        ANIMATION_END_NOW = Int(1);
        ANIMATION_LINEAR_TRANSFORM = Int(2);
        ANIMATION_PARALLEL = Int(4);
        ANIMATION_SLICE = Int(8); // 515
        ANIMATION_END_LOOP = Int(16); // 516
        ANIMATION_RELATIVE = Int(256);
        ANIMATION_CONTINUE = Int(512); // 515

        // database
        DATABASE_OPEN = Int(0);
        DATABASE_CLOSE = Int(1);
        DATABASE_ERROR_CODE = Int(2);
        DATABASE_ERROR = Int(3);
        DATABASE_QUERY_CLEAR = Int(4);
        DATABASE_QUERY_ADD = Int(5);
        DATABASE_QUERY_EXEC = Int(8);
        DATABASE_QUERY_NEXT = Int(9);
        DATABASE_QUERY_ABORT = Int(10);
        DATABASE_QUERY_RESET = Int(11);
        DATABASE_QUERY_ROWS_AFFECTED = Int(12);
        DATABASE_ROW_COLUMN_NAMES = Int(16);
        DATABASE_ROW_COLUMN_VALUE = Int(17);
        DATABASE_ROW_LIST = Int(18);

        // vis_flags (513)
        VIS_INHERIT_ICON = Int(1);
        VIS_INHERIT_ICON_STATE = Int(2);
        VIS_INHERIT_DIR = Int(4);
        VIS_INHERIT_LAYER = Int(8);
        VIS_INHERIT_PLANE = Int(16);
        VIS_INHERIT_ID = Int(32);
        VIS_UNDERLAY = Int(64);
        VIS_HIDE = Int(128);

        // color spaces (514)
        COLORSPACE_RGB = Int(0);
        COLORSPACE_HSV = Int(1);
        COLORSPACE_HSL = Int(2);
        COLORSPACE_HCY = Int(3);

        // world.Profile() (513)
        PROFILE_STOP = Int(1);
        PROFILE_CLEAR = Int(2);
        PROFILE_AVERAGE = Int(4);
        PROFILE_START = Int(0);
        PROFILE_REFRESH = Int(0);
        PROFILE_RESTART = Int(2);

        // generator functions (514)
        UNIFORM_RAND = Int(0);
        NORMAL_RAND = Int(1);
        LINEAR_RAND = Int(2);
        SQUARE_RAND = Int(3);

        // json encode flags (515)
        JSON_PRETTY_PRINT = Int(1);

        // json decode flags (515)
        JSON_STRICT = Int(1);
        JSON_ALLOW_COMMENTS = Int(2); // default
    }
}

/// Register BYOND builtins into the specified object tree.
pub fn register_builtins(tree: &mut ObjectTreeBuilder) {
    fn path(path: &'static [&'static str]) -> Constant {
        Constant::Prefab(Box::new(super::constants::Pop {
            path: path.iter().copied().map(Ident::from_static).collect(),
            vars: Default::default(),
        }))
    }

    macro_rules! path {
        ($(/$elem:ident)*) => {
            path(&[$(stringify!($elem),)*])
        }
    }
    macro_rules! int {
        ($e:expr) => {
            Constant::Float($e as f32)
        };
    }
    macro_rules! string {
        ($e:tt) => {
            Constant::String(ident!($e))
        };
    }

    dreammaker_macros::builtins_table! {
        #[dm_ref("/DM/vars")]
        var/const/vars;

        // enum /atom/var/dir
        #[dm_ref("/atom/var/dir")] {
            var/const/NORTH = int!(1);
            var/const/SOUTH = int!(2);
            var/const/EAST = int!(4);
            var/const/WEST = int!(8);
            var/const/NORTHEAST = int!(5);
            var/const/SOUTHEAST = int!(6);
            var/const/NORTHWEST = int!(9);
            var/const/SOUTHWEST = int!(10);
            var/const/UP = int!(16);
            var/const/DOWN = int!(32);
        }

        // enum /mob/var/sight
        #[dm_ref("/mob/var/sight")] {
            var/const/BLIND = int!(1);
            var/const/SEE_MOBS = int!(4);
            var/const/SEE_OBJS = int!(8);
            var/const/SEE_TURFS = int!(16);
            var/const/SEE_SELF = int!(32);
            var/const/SEE_INFRA = int!(64);
            var/const/SEE_PIXELS = int!(256);
            var/const/SEE_THRU = int!(512);
            var/const/SEE_BLACKNESS = int!(1024);
        }

        // enum /client/var/perspective
        #[dm_ref("/client/var/perspective")] {
            var/const/MOB_PERSPECTIVE = int!(0);
            var/const/EYE_PERSPECTIVE = int!(1);
            var/const/EDGE_PERSPECTIVE = int!(2);
        }

        // enum /world/var/movement_mode (514)
        #[dm_ref("/world/var/movement_mode")] {
            var/const/LEGACY_MOVEMENT_MODE = int!(0);
            var/const/TILE_MOVEMENT_MODE = int!(1);
            var/const/PIXEL_MOVEMENT_MODE = int!(2);
        }

        // layers
        #[dm_ref("/atom/var/overlays")]
        var/const/FLOAT_LAYER = int!(-1);
        #[dm_ref("/atom/var/layer")] {
            var/const/AREA_LAYER = int!(1);
            var/const/TURF_LAYER = int!(2);
            var/const/OBJ_LAYER = int!(3);
            var/const/MOB_LAYER = int!(4);
            var/const/FLY_LAYER = int!(5);
        }
        #[dm_ref("/{notes}/EFFECTS_LAYER")]
        var/const/EFFECTS_LAYER = int!(5000);
        #[dm_ref("/{notes}/TOPDOWN_LAYER")]
        var/const/TOPDOWN_LAYER = int!(10000);
        #[dm_ref("/{notes}/BACKGROUND_LAYER")]
        var/const/BACKGROUND_LAYER = int!(20000);
        #[dm_ref("/atom/var/plane")]
        var/const/FLOAT_PLANE = int!(-32767);

        // enum /world/var/map_format
        #[dm_ref("/{notes}/topdown")]
        var/const/TOPDOWN_MAP = int!(0);
        #[dm_ref("/{notes}/isometric")]
        var/const/ISOMETRIC_MAP = int!(1);
        #[dm_ref("/{notes}/side")]
        var/const/SIDE_MAP = int!(2);
        #[dm_ref("/{notes}/tiled-icons")]
        var/const/TILED_ICON_MAP = int!(32768);

        #[dm_ref("/proc/if")] {
            var/const/TRUE = int!(1);
            var/const/FALSE = int!(0);
        }

        // enum /mob/var/gender
        #[dm_ref("/mob/var/gender")] {
            var/const/MALE = string!("male");
            var/const/FEMALE = string!("female");
            var/const/NEUTER = string!("neuter");
            var/const/PLURAL = string!("plural");
        }

        // enum /DM/mouse/pointers
        #[dm_ref("/DM/mouse/pointers")] {
            var/const/MOUSE_INACTIVE_POINTER = int!(0);
            var/const/MOUSE_ACTIVE_POINTER = int!(1);
            var/const/MOUSE_DRAG_POINTER = int!(3);
            var/const/MOUSE_DROP_POINTER = int!(4);
            var/const/MOUSE_ARROW_POINTER = int!(5);
            var/const/MOUSE_CROSSHAIRS_POINTER = int!(6);
            var/const/MOUSE_HAND_POINTER = int!(7);
        }

        var/const/MOUSE_LEFT_BUTTON = int!(1);
        var/const/MOUSE_RIGHT_BUTTON = int!(2);
        var/const/MOUSE_MIDDLE_BUTTON = int!(4);
        var/const/MOUSE_CTRL_KEY = int!(8);
        var/const/MOUSE_SHIFT_KEY = int!(16);
        var/const/MOUSE_ALT_KEY = int!(32);

        // enum /world/var/system_type
        #[dm_ref("/world/var/system_type")] {
            var/const/MS_WINDOWS = string!("MS Windows");
            var/const/UNIX = string!("UNIX");
        }

        // enum /sound/var/status
        #[dm_ref("/sound/var/status")] {
            var/const/SOUND_MUTE = int!(1);
            var/const/SOUND_PAUSED = int!(2);
            var/const/SOUND_STREAM = int!(4);
            var/const/SOUND_UPDATE = int!(16);
        }

        // enum /atom/var/blend_mode
        #[dm_ref("/atom/var/blend_mode")] {
            var/const/BLEND_DEFAULT = int!(0);
            var/const/BLEND_OVERLAY = int!(1);
            var/const/BLEND_ADD = int!(2);
            var/const/BLEND_SUBTRACT = int!(3);
            var/const/BLEND_MULTIPLY = int!(4);
            var/const/BLEND_INSET_OVERLAY = int!(5);
        }

        // this is just a procstyle syntax wrapper for \ref[foo]
        proc/ref(A);

        // alpha mask filter, /{notes}/filters/alpha
        #[dm_ref("/{notes}/filters/alpha")] {
            var/const/MASK_INVERSE = int!(1);
            var/const/MASK_SWAP = int!(2);
        }

        // rgb filter, /{notes}/filters/color
        #[dm_ref("/{notes}/filters/color")] {
            var/const/FILTER_COLOR_RGB = int!(0);
            var/const/FILTER_COLOR_HSV = int!(1);
            var/const/FILTER_COLOR_HSL = int!(2);
            var/const/FILTER_COLOR_HCY = int!(3);
        }

        // layering / ray filter
        // described in /{notes}/filters/rays
        // also mentioned in /{notes}/filters/layer
        #[dm_ref("/{notes}/filters/rays")] {
            var/const/FILTER_OVERLAY = int!(1);
            var/const/FILTER_UNDERLAY = int!(2);
        }

        // wave filter / ripple filter
        #[dm_ref("/{notes}/filters/wave")] {
            var/const/WAVE_SIDEWAYS = int!(1);  // wave only, "/{notes}/filters/wave"
            var/const/WAVE_BOUNDED = int!(2);  // wave and also "/{notes}/filters/ripple"
        }

        // outline filter, /{notes}/filters/outline
        #[dm_ref("/{notes}/filters/outline")] {
            var/const/OUTLINE_SHARP = int!(1);
            var/const/OUTLINE_SQUARE = int!(2);
        }

        // global procs
        proc/abs(A);
        proc/addtext(Arg1, Arg2/*, ...*/);
        proc/alert(Usr/*=usr*/,Message,Title,Button1/*="Ok"*/,Button2,Button3);
        proc/animate(Object, time, loop, easing, flags, delay, tag, command, // +2 forms
            // these kwargs
            alpha, color, infra_luminosity, layer, maptext_width, maptext_height,
            maptext_x, maptext_y, luminosity, pixel_x, pixel_y, pixel_w, pixel_z,
            transform, dir, icon, icon_state, invisibility, maptext, suffix, appearance,
            dir, radius, space,
            // filters only
            size, x, y, offset, flags, repeat);
        proc/arccos(X);
        proc/arcsin(X);
        proc/arglist(List) as /list;  // special form
        proc/ascii2text(N);
        proc/block(Start,End) as /list/turf;
        proc/bounds(Ref/*=src*/, Dist/*=0*/) as /list/atom;  // +2 forms
        proc/bounds_dist(Ref, Target);
        proc/browse(Body,Options);
        proc/browse_rsc(File,FileName);
        proc/ckey(Key);
        proc/ckeyEx(Text);
        proc/cmptext(T1,T2/*,...*/);
        proc/cmptextEx(T1,T2/*,...*/);
        proc/copytext(T,Start/*=1*/,End/*=0*/);
        proc/cos(X);
        proc/fcopy(Src,Dst);
        proc/fcopy_rsc(File);
        proc/fdel(File);
        proc/fexists(File);
        proc/file(Path);
        proc/file2text(File);
        proc/filter(type,
            // see ast.rs for VALID_FILTER_TYPES
            size,
            color,
            x, y,
            offset,
            flags,
            border,
            render_source,
            icon,
            space,
            transform,
            blend_mode,
            density,
            threshold,
            factor,
            repeat,
            radius,
            falloff,
            alpha,
            name // 516
        ) as /dm_filter;
        proc/findlasttext(Haystack,Needle,Start=0,End=1);
        proc/findlasttextEx(Haystack,Needle,Start=0,End=1);
        proc/findtext(Haystack,Needle,Start=1,End=0);
        proc/findtextEx(Haystack,Needle,Start=1,End=0);
        proc/flick(Icon,Object);
        proc/flist(Path) as /list;
        proc/ftp(File,Name);
        proc/get_dir(Loc1,Loc2);
        proc/get_dist(Loc1,Loc2);
        proc/get_step(Ref,Dir) as /turf;
        proc/get_step_away(Ref,Trg,Max=5) as /turf;
        proc/get_step_rand(Ref) as /turf;
        proc/get_step_to(Ref,Trg,Min=0) as /turf;
        proc/get_step_towards(Ref,Trg) as /turf;
        proc/gradient(Gradient, index, space = COLORSPACE_RGB); // unsure how to handle (Item1, Item2, ..., index) form
        proc/hascall(Object,ProcName);
        proc/hearers(Depth=world.view,Center=usr) as /list/mob;
        proc/html_decode(HtmlText);
        proc/html_encode(PlainText);
        proc/icon(icon,icon_state,dir,frame,moving) as /icon;  // SNA
        proc/icon_states(Icon, mode=0) as /list;
        proc/image(icon,loc,icon_state,layer,dir,pixel_x,pixel_y,pixel_w,pixel_z) as /image;  // SNA
        proc/initial(Var);  // special form
        proc/input(Usr=usr,Message,Title,Default)/*as Type in List*/;  // special form
        proc/isarea(Loc1, Loc2/*,...*/);
        proc/isfile(File);
        proc/isicon(Icon);
        proc/isloc(Loc1, Loc2/*,...*/);
        proc/ismob(Loc1, Loc2/*,...*/);
        proc/isnull(Val);
        proc/isnum(Val);
        proc/isobj(Loc1, Loc2/*,...*/);
        proc/ispath(Val,Type); // +1 form
        proc/issaved(Var);  // special form? FALSE for global, const, tmp
        proc/istext(Val);
        proc/isturf(Loc1, Loc2/*,...*/);
        proc/istype(Val,Type);
        proc/jointext(List,Glue,Start=1,End=0);
        proc/json_decode(JSON);
        proc/json_encode(Value);
        proc/length(E);
        proc/lentext(T);  // deprecated
        proc/link(url);
        proc/list(A,B,C/*,...*/);  // +1 form
        proc/list2params(List);
        proc/load_resource(File, KeepTime); // 514 (special form?)
        proc/locate(Type)/*in Container*/;  // +3 forms
        proc/log(X=2.718, Y);
        proc/lowertext(T);
        proc/matrix() as /matrix;  // +2 forms
        proc/max(A,B,C/*,...*/);
        proc/md5(T);
        proc/min(A,B,C/*,...*/);
        proc/missile(Type,Start,End);
        proc/newlist(A,B,C/*,...*/) as /list;
        proc/nonspantext(Haystack,Needles,Start=1);
        proc/num2text(N,SigFig=6, Radix); // +1 form, (N,SigFig) (N, Digits, Radix)
        proc/obounds(Ref=src, Dist=0) as /list/atom;  // +1 form
        proc/ohearers(Depth=world.view,Center=usr) as /list/mob;
        proc/orange(Dist,Center=usr) as /list/atom;
        proc/output(msg, control);
        proc/oview(Dist,Center=usr) as /list/atom;
        proc/oviewers(Depth=world.view,Center=usr) as /list/mob;
        proc/params2list(Params) as /list;
        proc/pick(Val1,Val2/*,...*/);  // also has a special form
        proc/prob(P);
        proc/rand(L=0,H);  // +1 form
        proc/rand_seed(Seed);
        proc/range(Dist,Center=usr) as /list/atom;
        proc/regex(pattern, flags) as /regex;  // +1 form
        proc/REGEX_QUOTE(text);
        proc/REGEX_QUOTE_REPLACEMENT(text);
        proc/replacetext(Haystack,Needle,Replacement,Start=1,End=0);
        proc/replacetextEx(Haystack,Needle,Replacement,Start=1,End=0);
        proc/rgb(R,G,B,A=null,space,red,blue,green,alpha,h,hue,s,saturation,c,chroma,v,value,l,y,luminance); // [r,g,b|h,s,[v|l|y]],(a),(space)
        proc/rgb2num(color, space) as /list;
        proc/roll(ndice=1,sides);  // +1 form
        proc/round(A,B=null);
        proc/run(File);
        proc/shell(Command);
        proc/shutdown(Addr,Natural=0);
        proc/sin(X);
        proc/sleep(Delay);
        proc/sorttext(T1,T2/*,...*/);
        proc/sorttextEx(T1,T2/*,...*/);
        proc/sound(file,repeat=0,wait,channel,volume) as /sound;  // SNA
        proc/spantext(Haystack,Needles,Start=1);
        proc/splicetext(Text,Start=1,End=0,Insert="");
        proc/splittext(Text,Delimiter,Start=1,End=0,include_delimiters=0) as /list;
        proc/sqrt(A);
        proc/startup(File,Port=0,Options/*,...*/);
        proc/stat(Name,Value);
        proc/statpanel(Panel,Name,Value);
        proc/step(Ref,Dir,Speed=0);
        proc/step_away(Ref,Trg,Max=5,Speed=0);
        proc/step_rand(Ref,Speed=0);
        proc/step_to(Ref,Trg,Min=0,Speed=0);
        proc/step_towards(Ref,Trg,Speed);
        proc/text(FormatText,Args);
        proc/text2ascii(T,pos=1);
        proc/text2file(Text,File);
        proc/text2num(T, Radix);
        proc/text2path(T);
        proc/time2text(timestamp,format,timezone);
        proc/turn(Dir,Angle);  // +2 forms
        proc/typesof(Type1,Type2/*,...*/) as /list;
        proc/uppertext(T);
        proc/url_decode(UrlText);
        proc/url_encode(PlainText, format=0);
        proc/view(Dist=5,Center=usr) as /list/atom;
        proc/viewers(Depth=world.view,Center=usr) as /list/mob;
        proc/walk(Ref,Dir,Lag=0,Speed=0);
        proc/walk_away(Ref,Trg,Max=5,Lag=0,Speed=0);
        proc/walk_rand(Ref,Lag=0,Speed=0);
        proc/walk_to(Ref,Trg,Min=0,Lag=0,Speed=0);
        proc/walk_towards(Ref,Trg,Lag=0,Speed=0);
        proc/winclone(player, window_name, clone_name);
        proc/winexists(player, control_id);
        proc/winget(player, control_id, params);
        proc/winset(player, control_id, params);
        proc/winshow(player, window, show=1);
        proc/CRASH(message);  // kind of special, but let's pretend

        proc/values_cut_over(Alist, Max, inclusive=0);
        proc/values_cut_under(Alist, Max, inclusive=0);
        proc/values_dot(A, B);
        proc/values_product(Alist);
        proc/values_sum(Alist);

        // database builtin procs
        proc/_dm_db_new_query();
        proc/_dm_db_execute(db_query, sql_query, db_connection, cursor_handler, unknown);
        proc/_dm_db_next_row(db_query, item, conversions);
        proc/_dm_db_rows_affected(db_query);
        proc/_dm_db_row_count(db_query);
        proc/_dm_db_error_msg(db_query);
        proc/_dm_db_columns(db_query, db_column);
        proc/_dm_db_close(db_query);
        proc/_dm_db_new_con();
        proc/_dm_db_connect(db_con, dbi_handler, user_handler, password_handler, cursor_handler, unknown);
        proc/_dm_db_quote(db_con, _str);
        proc/_dm_db_is_connected(db_con);

        /*
        These root types expose a subset of /datum's builtins, but are not
        parented to it:

                    type  parent_type  vars  tag  New  Del  Topic  Read  Write
        world                          yes        yes  yes  yes
        list        yes   yes          yes   yes
        savefile    yes   yes          yes   yes  yes  yes
        client      yes   yes          yes   yes  yes  yes  yes

        Most other root types have an implicit `parent_type = /datum`.
        */
        datum;
        datum/var/const/type;  // not editable
        datum/var/const/parent_type;  // not editable
        datum/var/tag;
        datum/var/const/list/vars;  // not editable
        datum/proc/New();
        datum/proc/Del();
        datum/proc/Read(/*savefile*/F);
        datum/proc/Topic(href, href_list);
        datum/proc/Write(/*savefile*/F);

        list;
        list/var/const/type;
        list/var/const/parent_type;
        list/var/tag;
        list/var/const/list/vars;
        list/proc/operator[]();
        list/proc/Add(Item1, Item2/*,...*/);
        list/proc/Copy(Start=1, End=0) as /list;
        list/proc/Cut(Start=1, End=0);
        list/proc/Find(Elem, Start=1, End=0);
        list/proc/Insert(Index, Item1, Item2/*,...*/);
        list/proc/Join(Glue, Start=1, End=0);
        list/proc/Remove(Item1, Item2/*,...*/);
        list/proc/Splice(Start=1, End=0, Item1, Item2/*,...*/); // 514
        list/proc/Swap(Index1, Index2);
        list/var/len;

        // 516
        alist;
        alist/var/const/type;
        alist/var/const/parent_type;
        alist/var/tag;
        alist/proc/operator[]();
        alist/proc/Add(Item1, Item2/*,...*/);
        alist/proc/Copy(Start=1, End=0) as /alist;
        alist/proc/Cut(Start=1, End=0);
        alist/proc/Find(Elem, Start=1, End=0);
        alist/proc/Insert(Index, Item1, Item2/*,...*/);
        alist/proc/Join(Glue, Start=1, End=0);
        alist/proc/Remove(Item1, Item2/*,...*/);
        alist/proc/Splice(Start=1, End=0, Item1, Item2/*,...*/);
        alist/proc/Swap(Index1, Index2);
        alist/var/len;
        alist/var/const/list/vars;
        alist/proc/RemoveAll(Item1/*, ...*/);

        atom/parent_type = path!(/datum);
        atom/var/alpha = int!(255);
        atom/var/tmp/image/appearance;  // not editable
        atom/var/appearance_flags = int!(0);
        atom/var/blend_mode = int!(0);
        atom/var/color;
        atom/var/list/atom/contents;  // TODO: editable on movables only
        atom/var/density = int!(0);
        atom/var/desc = string!("");
        atom/var/dir = int!(2);
        atom/var/gender = string!("neuter");
        atom/var/icon;
        atom/var/icon_state;
        atom/var/invisibility = int!(0);
        atom/var/infra_luminosity = int!(0);
        atom/var/tmp/atom/loc;  // not editable
        atom/var/layer = int!(1);
        atom/var/luminosity = int!(0);
        atom/var/maptext;  // all maptext vars not editable, but it's not obvious why
        atom/var/maptext_width = int!(32);
        atom/var/maptext_height = int!(32);
        atom/var/maptext_x = int!(0);
        atom/var/maptext_y = int!(0);
        atom/var/mouse_over_pointer = int!(0);
        atom/var/mouse_drag_pointer = int!(0);
        atom/var/mouse_drop_pointer = int!(1);
        atom/var/mouse_drop_zone = int!(0);
        atom/var/mouse_opacity = int!(1);
        atom/var/name;
        atom/var/opacity = int!(0);
        atom/var/tmp/list/overlays;  // not editable
        atom/var/override;  // docs say it only does anything on images, but DM accepts it here
        atom/var/pixel_x = int!(0);
        atom/var/pixel_y = int!(0);
        atom/var/pixel_w = int!(0);
        atom/var/pixel_z = int!(0);

        // 516
        atom/var/icon_w = int!(0);
        atom/var/icon_z = int!(0);
        atom/var/pixloc/pixloc;

        atom/var/plane = int!(0);
        atom/var/suffix = string!("");
        atom/var/text;
        atom/var/matrix/transform;
        atom/var/tmp/list/underlays;  // not editable
        atom/var/tmp/list/verbs;  // not editable
        atom/var/tmp/x;  // not editable
        atom/var/tmp/y;  // not editable
        atom/var/tmp/z;  // not editable
        atom/var/list/filters;
        atom/proc/Click(location, control, params);
        atom/proc/Cross(/*atom/movable*/O);
        atom/proc/Crossed(/*atom/movable*/O);
        atom/proc/DblClick(location, control, params);
        atom/proc/Enter(/*atom/movable*/O, /*atom*/oldloc);
        atom/proc/Entered(/*atom/movable*/Obj, /*atom*/OldLoc);
        atom/proc/Exit(/*atom/movable*/O, /*atom*/newloc);
        atom/proc/Exited(/*atom/movable*/Obj, /*atom*/newloc);
        atom/proc/MouseDown(location, control, params);
        atom/proc/MouseDrag(over_object, src_location, over_location, src_control, over_control, params);
        atom/proc/MouseDrop(over_object, src_location, over_location, src_control, over_control, params);
        atom/proc/MouseEntered(location, control, params);
        atom/proc/MouseExited(location, control, params);
        atom/proc/MouseMove(location, control, params);
        atom/proc/MouseUp(location, control, params);
        atom/proc/MouseWheel(delta_x, delta_y, location, control, params);
        atom/New(loc);
        atom/proc/Stat();
        atom/proc/Uncross(/*atom/movable*/O);
        atom/proc/Uncrossed(/*atom/movable*/O);

        atom/movable;
        atom/movable/var/animate_movement = int!(1);
        atom/movable/var/bound_x = int!(0);
        atom/movable/var/bound_y = int!(0);
        atom/movable/var/bound_width = int!(32);
        atom/movable/var/bound_height = int!(32);
        atom/movable/var/bounds;
        atom/movable/var/tmp/list/locs;  // not editable
        atom/movable/var/screen_loc;
        atom/movable/var/glide_size = int!(0);
        atom/movable/var/pixel_step_size;  // old name of glide_size
        atom/movable/var/particles/particles;
        atom/movable/var/step_size = int!(32);
        atom/movable/var/step_x = int!(0);
        atom/movable/var/step_y = int!(0);
        atom/movable/var/list/vis_contents;
        atom/movable/var/tmp/list/vis_locs;
        atom/movable/proc/Bump(/*atom*/Obstacle);
        atom/movable/proc/Move(NewLoc, Dir/*=0*/, step_x/*=0*/, step_y/*=0*/);

        area/parent_type = path!(/atom);
        area/layer = int!(1);
        area/luminosity = int!(1);

        turf/parent_type = path!(/atom);
        turf/layer = int!(2);
        turf/var/list/vis_contents;
        turf/var/tmp/list/vis_locs;

        obj/parent_type = path!(/atom/movable);
        obj/layer = int!(3);

        mob/parent_type = path!(/atom/movable);
        mob/layer = int!(4);
        mob/var/tmp/ckey;  // not editable, use key instead
        mob/var/tmp/client/client;  // not editable
        mob/var/list/group;  // not editable, but it's not obvious why
        mob/var/key;
        mob/var/see_infrared;
        mob/var/see_invisible;
        mob/var/see_in_dark;
        mob/var/sight;
        mob/proc/Login();
        mob/proc/Logout();

        world;
        world/var/const/list/vars;
        world/proc/New();
        world/proc/Del();
        world/proc/Topic(T, Addr, Master, Keys);
        var/static/world/world;
        world/var/address;
        world/var/area = path!(/area);
        world/var/byond_build = int!(DM_BUILD);
        world/var/byond_version = int!(DM_VERSION);
        world/var/cache_lifespan = int!(30);
        world/var/list/atom/contents;
        world/var/cpu;
        world/var/executor;
        world/var/fps = int!(10);
        world/var/game_state = int!(0);
        world/var/host;
        world/var/hub;
        world/var/hub_password;
        world/var/icon_size = int!(32);
        world/var/internet_address;
        world/var/log;
        world/var/loop_checks = int!(1);
        world/var/map_cpu;
        world/var/map_format = int!(0); // TOPDOWN_MAP
        world/var/maxx;
        world/var/maxy;
        world/var/maxz;
        world/var/mob = path!(/mob);
        world/var/name = string!("byond");
        world/var/list/params;
        world/var/port;
        world/var/process;
        world/var/realtime;
        world/var/reachable;
        world/var/sleep_offline = int!(0);
        world/var/status;
        world/var/system_type;
        world/var/tick_lag = int!(1);
        world/var/tick_usage;
        world/var/turf = path!(/turf);
        world/var/time;
        world/var/timeofday;
        world/var/timezone; // 514
        world/var/url;
        world/var/version = int!(0);
        world/var/view = int!(5);
        world/var/visibility = int!(1);
        world/var/movement_mode = int!(0);  // LEGACY_MOVEMENT_MODE
        world/proc/AddCredits(player, credits, note);
        world/proc/ClearMedal(medal, player);
        world/proc/Export(Addr, File, Persist, Clients);
        world/proc/GetConfig(config_set, param);
        world/proc/GetCredits(player);
        world/proc/GetMedal(medal, player);
        world/proc/GetScores(key, fields, count, skip);
        world/proc/Import();
        world/proc/IsBanned(key, address, computer_id, type);
        world/proc/IsSubscribed(player);
        world/proc/OpenPort(port);
        world/proc/PayCredits(player, credits, note);
        world/proc/Profile(command, type=null, format);
        world/proc/Reboot(reason);
        world/proc/Repop();
        world/proc/SetConfig(config_set, param, value);
        world/proc/SetMedal(medal, player);
        world/proc/SetScores(key, fields);
        world/proc/Error(exception);

        client;
        client/var/const/type;
        client/var/const/parent_type;
        client/var/tag;
        client/var/const/list/vars;
        client/proc/New();
        client/proc/Del();
        client/proc/Topic(href, href_list, hsrc);
        client/var/address;
        client/var/authenticate;
        client/var/bounds;
        client/var/bound_x;
        client/var/bound_y;
        client/var/bound_width;
        client/var/bound_height;
        client/var/byond_version;
        client/var/byond_build;
        client/var/CGI;
        client/var/ckey;
        client/var/color;
        client/var/command_text;
        client/var/connection;
        client/var/control_freak = int!(0);
        client/var/computer_id;
        client/var/default_verb_category = string!("Commands");
        client/var/dir = int!(1);  // NORTH
        client/var/edge_limit;
        client/var/eye;
        client/var/fps = int!(0);
        client/var/gender;
        client/var/glide_size = int!(0);
        client/var/list/images;
        client/var/inactivity;
        client/var/key;
        client/var/lazy_eye;
        client/var/mob/mob;
        client/var/mouse_pointer_icon;
        client/var/perspective = int!(0);  // MOB_PERSPECTIVE
        client/var/pixel_step_size;  // old name of glide_size
        client/var/pixel_x = int!(0);
        client/var/pixel_y = int!(0);
        client/var/pixel_w = int!(0);
        client/var/pixel_z = int!(0);
        client/var/preload_rsc = int!(1);
        client/var/list/screen;
        client/var/script;
        client/var/show_map = int!(1);
        client/var/show_popup_menus = int!(1);
        client/var/show_verb_panel = int!(1);
        client/var/statobj;
        client/var/statpanel;
        client/var/tick_lag = int!(0);
        client/var/timezone; // 514
        client/var/list/verbs;
        client/var/view;
        client/var/virtual_eye;
        client/proc/AllowUpload(filename, filelength);
        client/proc/Center();
        client/proc/CheckPassport(passport_identifier);
        client/proc/Click(object, location, control, params);
        client/proc/Command(command);
        client/proc/DblClick(object, location, control, params);
        client/proc/East();
        client/proc/Export(file);
        client/proc/GetAPI();
        client/proc/Import(Query);
        client/proc/IsByondMember();
        client/proc/MouseDown(object, location, control, params);
        client/proc/MouseDrag(src_object, over_object, src_location, over_location, src_control, over_control, params);
        client/proc/MouseDrop(over_object, src_location, over_location, src_control, over_control, params);
        client/proc/MouseEntered(object, location, control, params);
        client/proc/MouseExited(object, location, control, params);
        client/proc/MouseMove(object, location, control, params);
        client/proc/MouseUp(object, location, control, params);
        client/proc/MouseWheel(object, delta_x, delta_y, location, control, params);
        client/proc/Move(loc, dir);
        client/proc/North();
        client/proc/Northeast();
        client/proc/Northwest();
        client/proc/SendPage(msg, recipient, options);
        client/proc/SetAPI();
        client/proc/South();
        client/proc/Southeast();
        client/proc/Southwest();
        client/proc/Stat();
        client/proc/West();

        sound;
        sound/var/file;
        sound/var/repeat;
        sound/var/wait;
        sound/var/channel;
        sound/var/frequency = int!(0);
        sound/var/pan = int!(0);
        sound/var/volume = int!(100);
        sound/var/priority = int!(0);
        sound/var/status = int!(0);
        sound/var/environment = int!(-1);
        sound/var/echo;
        sound/var/x = int!(0);
        sound/var/y = int!(0);
        sound/var/z = int!(0);
        sound/var/falloff = int!(1);
        // only used by client.SoundQuery() for now:
        sound/var/offset = int!(0);
        sound/var/len = int!(0);
        sound/proc/RscFile();

        // 516
        sound/var/tmp/atom;
        sound/var/transform;

        sound/New(file, repeat, wait, channel, volume);

        icon;
        icon/var/icon;
        icon/proc/Blend(icon, function/*=ICON_ADD*/, x/*=1*/, y/*=1*/);
        icon/proc/Crop(x1, y1, x2, y2);
        icon/proc/DrawBox(rgb, x1, y1, x2/*=x1*/, y2/*=y1*/);
        icon/proc/Flip(dir);
        icon/proc/GetPixel(x, y, icon_state, dir/*=0*/, frame/*=0*/, moving/*=-1*/);
        icon/proc/Width();
        icon/proc/IconStates(mode/*=0*/);
        icon/proc/Insert(new_icon, icon_state, dir, frame, moving, delay);
        icon/proc/MapColors(/*...*/);
        icon/New(icon, icon_state, dir, frame, moving);
        icon/proc/Scale(width, height);
        icon/proc/SetIntensity(r, g/*=r*/, b/*=r*/);
        icon/proc/Shift(dir, offset, wrap/*=0*/);
        icon/proc/SwapColor(old_rgba, new_rgba);
        icon/proc/Turn(angle);
        icon/proc/Height();
        icon/proc/RscFile();

        matrix;
        matrix/var/a;
        matrix/var/b;
        matrix/var/c;
        matrix/var/d;
        matrix/var/e;
        matrix/var/f;
        matrix/New();
        matrix/proc/Multiply(m) as /matrix;
        matrix/proc/Add(m) as /matrix;
        matrix/proc/Subtract(m) as /matrix;
        matrix/proc/Invert() as /matrix;
        matrix/proc/Turn(a) as /matrix;
        matrix/proc/Scale(x, y) as /matrix;
        matrix/proc/Translate(x, y) as /matrix;
        matrix/proc/Interpolate(m2, t) as /matrix;

        exception;
        exception/var/name;
        exception/var/desc;
        exception/var/file;
        exception/var/line;
        exception/New(name, file, line);

        regex;
        regex/var/name;
        regex/var/flags;
        regex/var/text;
        regex/var/match;
        regex/var/list/group;
        regex/var/index;
        regex/var/next;
        regex/var/_binobj;
        regex/New(text, flags);
        regex/proc/Find(text, start, end);
        regex/proc/Replace(text, rep, start, end);

        database;
        database/var/_binobj;
        database/proc/Close();
        database/proc/Error();
        database/proc/ErrorMsg();
        database/proc/Open(filename);
        database/proc/New(filename);

        database/query/var/database/database;
        database/query/proc/Add(text, item1, item2 /*...*/);
        database/query/proc/Clear();
        database/query/proc/Close();
        database/query/proc/Columns(column);
        database/query/proc/Error();
        database/query/proc/ErrorMsg();
        database/query/proc/Execute(database);
        database/query/proc/GetColumn(column);
        database/query/proc/GetRowData();
        database/query/proc/New(text, item1, item2 /*...*/);
        database/query/proc/NextRow();
        database/query/proc/Reset();
        database/query/proc/RowsAffected();

        image;
        image/var/alpha = int!(255);
        image/var/image/appearance;
        image/var/appearance_flags = int!(0);
        image/var/blend_mode = int!(0);
        image/var/color;
        image/var/desc = string!("");
        image/var/icon;
        image/var/icon_state;
        image/var/text;
        image/var/dir = int!(2);
        image/var/list/underlays;
        image/var/list/overlays;
        image/var/atom/loc;
        image/var/layer = int!(5);
        image/var/maptext;
        image/var/maptext_width;
        image/var/maptext_height;
        image/var/maptext_x;
        image/var/maptext_y;
        image/var/pixel_x;
        image/var/pixel_y;
        image/var/pixel_w;
        image/var/pixel_z;

        // 516
        image/var/icon_w;
        image/var/icon_z;

        image/var/plane;
        image/var/render_source;
        image/var/render_target;
        image/var/x;
        image/var/y;
        image/var/z;
        image/var/override;
        image/var/matrix/transform;
        image/var/list/vis_contents;
        image/var/list/filters;
        // undocumented /image vars
        image/var/animate_movement;
        image/var/density;
        image/var/gender;
        image/var/invisibility;
        image/var/luminosity;
        image/var/mouse_drag_pointer;
        image/var/mouse_drop_pointer;
        image/var/mouse_drop_zone;
        image/var/mouse_opacity;
        image/var/mouse_over_pointer;
        image/var/name;
        image/var/opacity;
        image/var/screen_loc;
        image/var/suffix = string!("");
        image/var/list/verbs;
        image/var/list/contents;
        image/var/glide_size;
        image/var/pixel_step_size;
        image/var/infra_luminosity;
        image/proc/Bump(Obstacle);
        image/proc/Move(NewLoc, Dir, step_x, step_y);

        image/New(icon, loc, icon_state, layer, dir);

        // The BYOND reference states:
        //
        // > The /mutable_appearance datum is technically a descendant of
        // > /image, but this is only for convenience, and should not be relied
        // > on for any other purpose as it is subject to change in future
        // > versions.
        //
        // It then lists which vars are actually documented to exist on mutable
        // appearances. In order to be compatible with some unusual usage of
        // images and mutable appearances in the wild, SpacemanDMM reproduces
        // the reality of the DM compiler in this case rather than what the
        // documentation reports.
        mutable_appearance/parent_type = path!(/image);
        mutable_appearance/var/pixloc/pixloc;
        mutable_appearance/var/vis_flags = int!(0);
        mutable_appearance/var/list/vis_locs;

        savefile;
        savefile/var/const/type;
        savefile/var/const/parent_type;
        savefile/var/tag;
        savefile/var/const/list/vars;
        savefile/proc/New(filename, timeout);
        savefile/proc/Del();
        savefile/var/cd;
        savefile/var/list/dir;
        savefile/var/eof;
        savefile/var/name;
        savefile/proc/operator[]();
        savefile/proc/ExportText(/* path=cd, file */);
        savefile/proc/Flush();
        savefile/proc/ImportText(/* path=cd, file */);
        savefile/proc/Lock(timeout);
        savefile/proc/Unlock();

        //512 stuff

        // /dm_filter is a hidden type that can be used to manipulate filter
        // instances without using the runtime search operator (:). It does
        // not descend from datum, cannot be subtyped, and can only be created
        // successfully by a valid call to proc/filter(...). All filter types
        // create the same kind of /dm_filter, but with different properties.
        dm_filter;
        dm_filter/var/const/type;
        dm_filter/var/x;
        dm_filter/var/y;
        dm_filter/var/icon;
        dm_filter/var/render_source;
        dm_filter/var/flags;
        dm_filter/var/size;
        dm_filter/var/threshold;
        dm_filter/var/offset;
        dm_filter/var/alpha;
        dm_filter/var/color;
        dm_filter/var/space;
        dm_filter/var/transform;
        dm_filter/var/blend_mode;
        dm_filter/var/density;
        dm_filter/var/factor;
        dm_filter/var/repeat;
        dm_filter/var/radius;
        dm_filter/var/falloff;
        dm_filter/var/name; // 516

        // 513 stuff
        proc/arctan(A,B);
        proc/clamp(NumberOrList,Low,High);
        proc/islist(List);
        proc/ismovable(Loc1, Loc2/*,...*/);
        proc/sha1(StringOrFile);
        proc/tan(A);

        // text procs
        proc/length_char(E);
        proc/text2ascii_char(T,pos=1);
        proc/copytext_char(T,Start/*=1*/,End/*=0*/);
        proc/findtext_char(Haystack,Needle,Start=1,End=0);
        proc/findtextEx_char(Haystack,Needle,Start=1,End=0);
        proc/findlasttext_char(Haystack,Needle,Start=0,End=1);
        proc/findlasttextEx_char(Haystack,Needle,Start=0,End=1);
        proc/replacetext_char(Haystack,Needle,Replacement,Start=1,End=0);
        proc/replacetextEx_char(Haystack,Needle,Replacement,Start=1,End=0);
        proc/spantext_char(Haystack,Needles,Start=1);
        proc/nonspantext_char(Haystack,Needles,Start=1);
        proc/splittext_char(Text,Delimiter,Start=1,End=0,include_delimiters=0);
        proc/splicetext_char(Text,Start=1,End=0,Insert=""); // 514

        atom/var/render_target;
        atom/var/render_source;
        atom/movable/var/vis_flags = int!(0);
        turf/var/vis_flags = int!(0);

        client/proc/MeasureText(text, style, width/*=0*/);
        client/proc/SoundQuery();

        regex/proc/Find_char(text, start, end);
        regex/proc/Replace_char(text, rep, start, end);

        // 514 stuff

        generator;
        generator/var/_binobj;
        generator/proc/Rand();
        generator/proc/Turn(a);

        /proc/generator(type, A, B, rand);

        particles;
        particles/var/width;
        particles/var/height;
        particles/var/spawning;
        particles/var/count;
        particles/var/bound1;
        particles/var/bound2;
        particles/var/gravity;
        particles/var/gradient;
        particles/var/transform;
        particles/var/lifespan;
        particles/var/fade;
        particles/var/fadein;
        particles/var/position;
        particles/var/velocity;
        particles/var/color;
        particles/var/color_change;
        particles/var/friction;
        particles/var/icon;
        particles/var/icon_state;
        particles/var/scale;
        particles/var/grow;
        particles/var/rotation;
        particles/var/spin;
        particles/var/drift;

        //515 stuff

        proc/ceil(A);
        proc/floor(A);
        proc/fract(A);
        proc/ftime(File, IsCreationTime);
        proc/get_steps_to(Ref, Trg, Min=0) as /list;
        proc/isinf(A);
        proc/isnan(A);
        proc/ispointer(Value);
        proc/nameof(VarPathProcRef);
        proc/noise_hash(param1/*, ...*/);
        proc/refcount(Object);
        proc/trimtext(Text);
        proc/trunc(A);
        proc/bound_pixloc(Atom, Dir) as /pixloc;

        client/proc/RenderIcon(object);

        savefile/var/byond_build = int!(0);
        savefile/var/byond_version = int!(0);


        sound/var/params;
        sound/var/pitch = int!(0);

        list/proc/RemoveAll(Item1/*, ...*/);

        world/proc/Tick();

        // 516
        proc/lerp(A, B, factor);
        proc/sign(A);
        proc/astype(Val, Type);
        proc/alist(A/* =a */,B/* =b */,C/* =c */);

        proc/load_ext(LibName, FuncName);

        callee;
        callee/var/list/args;
        callee/var/callee/caller;
        callee/var/category;
        callee/var/desc;
        callee/var/file;
        callee/var/name;
        callee/var/line;
        callee/var/proc;
        callee/var/src;
        callee/var/type;
        callee/var/mob/usr;
        callee/var/invisibility;  // undocumented alias for proc.invisibility

        proc/pixloc(x, y, z) as /pixloc;

        pixloc;
        pixloc/var/const/type;
        pixloc/var/loc;
        pixloc/var/step_x;
        pixloc/var/step_y;
        pixloc/var/x;
        pixloc/var/y;
        pixloc/var/z;
        // undocumented, but DM accepts them and types the result
        pixloc/proc/Copy() as /pixloc;
        pixloc/proc/Interpolate(B, t) as /pixloc;
        pixloc/proc/Normalize() as /pixloc;

        proc/vector(x, y, z) as /vector;

        vector;
        vector/var/const/type;
        vector/var/len;
        vector/var/size;
        vector/var/x;
        vector/var/y;
        vector/var/z;

        vector/proc/operator[]();
        vector/proc/Cross(B) as /vector;
        vector/proc/Copy() as /vector;  // undocumented
        vector/proc/Dot(B);
        vector/proc/Interpolate(B, t) as /vector;
        vector/proc/Normalize() as /vector;
        vector/proc/Turn(B) as /vector;
    };
}

impl DocCollection {
    fn dm_ref(&mut self, hash: &'static str) -> &mut Self {
        self.builtin_docs = BuiltinDocs::ReferenceHash(hash);
        self
    }
}
