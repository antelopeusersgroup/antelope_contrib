import getopt

try:
    from obspy import read_inventory
except Exception as __:
    print(
        "cannot load obspy module. Maybe you need to install obspy: (pip install obspy) ?"
    )

# Import Antelope modules
import antelope.datascope as ds
import antelope.stock as stock
import antelope.elog as elog


def usage(progname):
    print(progname, "[-vd] [-i fmt] [-o fmt] filein db")
    print()
    print("\t-i input format network|station|channel|response (defaults to channel)")


progname = sys.argv[0].split("/")[-1]
elog.init(progname)
pfname = progname


input_format = None  # None means automatic format detection
output_format = "STATIONXML"  # None means automatic format detection
verbose = False
debug = False
opts = []
args = []
try:
    opts, args = getopt.getopt(sys.argv[1:], "vdi:o:", "")
except getopt.GetoptError:
    usage(progname)
    elog.die("Illegal option")
    sys.exit(2)

for o, a in opts:
    if o == "-v":
        verbose = True
    elif o == "-d":
        debug = True
    elif o == "-i":
        input_format = a
    elif o == "-o":
        output_format = a


if len(args) != 2:
    usage(progname)
    sys.exit(1)

filein = args[0]
fileout = args[1]

try:
    inventory = read_inventory(filein, format=input_format)
except Exception as __:
    print("problem reading inventory file %s" % filein)
    print("maybe the automatic detection of the format did not work ?")
    print("You can specify the input format with the parameter -i")
    print(
        "possible formats are 'INVENTORYXML', 'RESP', 'SC3ML', 'SEED', 'STATIONTXT', 'STATIONXML' or 'XSEED'"
    )
    print("check the ObsPy documentation for details:")
    print(
        "https://docs.obspy.org/packages/autogen/obspy.core.inventory.inventory.read_inventory.html#obspy.core.inventory.inventory.read_inventory"
    )
    sys.exit(1)
try:
    inventory.write(fileout, format=output_format)
except Exception as __:
    print(
        "problem writing inventory file %s using format %s" % (fileout, output_format)
    )
    print("The default output format is 'STATIONXML".)
    print("You can specify the output format with the parameter -o")
    print(
        "possible output formats are 'CSS', 'KML', 'SACPZ', 'SHAPEFILE, 'STATIONTXT' os 'STATIONXML'"
    )
    print("check the ObsPy documentation for details:")
    print(
        "https://docs.obspy.org/packages/autogen/obspy.core.inventory.inventory.Inventory.write.html#obspy.core.inventory.inventory.Inventory.write"
    )
    sys.exit(1)
sys.exit(0)
